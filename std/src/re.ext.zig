// The NotImplemented bodies of re.act, with pcre2.
//
// A Pattern owns compiled code, which pcre2 allocates with malloc, its JIT
// code included. A finalizer of the Pattern frees it. The code is complete,
// JIT compilation included, before it is stored in _code, so no actor matches
// with code that is still being compiled.
//
// A Pattern restored from the database, or made by deserialize, has None in
// _code. The first match compiles the pattern again, while other actors may
// share the Pattern. Actors on several threads can do that at once with one
// Pattern. The first to publish its code with a compare-and-swap on _code
// registers the finalizer, and the others free their code and take the
// published one.
//
// _match, behind the module function match, compiles its pattern for the one
// call and frees the code before it returns or raises.
//
// pcre2 does not change compiled code while it matches, so actors on several
// threads can match with one Pattern at once.
//
// The match data and the backtracking frames of pcre2_match (at least 20 KiB
// per match-data block with the default heap limit) are on malloc:
// pcre2_match_data_create without a general context uses malloc for both.
// count and replace use one block for the whole scan. A Search or a Scan
// holds the block and frees it when its work is done or raises: a pcre2
// error, a group that starts or ends inside a character, or a failed
// allocation while the result is built.
//
// The match data and the frames point into the bytes of the subject str and
// into the code. The collector does not scan malloc memory, but the text in
// the Search or the Scan keeps the subject's bytes reachable, and
// common.reachable(self) keeps the Pattern, and with it the code, reachable
// until pcre2's memory is freed.

const std = @import("std");
const acton = @import("acton_zig");
const common = acton.common;

const Word = common.Word;
const Class = common.Class;
const Str = common.Str;
const List = common.List;
const Hashable = common.Hashable;
const Exception = common.Exception;
const NoneType = common.Opaque("struct B_NoneType");
const Dict = common.Opaque("struct B_dict");
const DictBase = common.Opaque("struct B_dict_base");
const Match = common.Opaque("struct stdQ_reQ_Match");

const utf = 0x00080000;
const no_utf_check = 0x40000000;
const no_jit = 0x00002000;
const jit_complete = 0x00000001;
const error_nomatch = -1;
const error_jit_stacklimit = -46;
const error_nomemory = -48;
const unset = std.math.maxInt(usize);

// What pcre2_pattern_info tells
const info_capturecount = 4;
const info_matchlimit = 14;
const info_namecount = 17;
const info_nameentrysize = 18;
const info_nametable = 19;
const info_depthlimit = 21;
const info_heaplimit = 25;

pub const c_include =
    \\#define PCRE2_CODE_UNIT_WIDTH 8
    \\#define PCRE2_STATIC
    \\#include <pcre2.h>
;

pub const c_values = .{
    .{ "PCRE2_UTF", utf },
    .{ "PCRE2_NO_UTF_CHECK", no_utf_check },
    .{ "PCRE2_NO_JIT", no_jit },
    .{ "PCRE2_JIT_COMPLETE", jit_complete },
    .{ "PCRE2_ERROR_NOMATCH", error_nomatch },
    .{ "PCRE2_ERROR_JIT_STACKLIMIT", error_jit_stacklimit },
    .{ "PCRE2_ERROR_NOMEMORY", error_nomemory },
    .{ "PCRE2_INFO_CAPTURECOUNT", info_capturecount },
    .{ "PCRE2_INFO_MATCHLIMIT", info_matchlimit },
    .{ "PCRE2_INFO_NAMECOUNT", info_namecount },
    .{ "PCRE2_INFO_NAMEENTRYSIZE", info_nameentrysize },
    .{ "PCRE2_INFO_NAMETABLE", info_nametable },
    .{ "PCRE2_INFO_DEPTHLIMIT", info_depthlimit },
    .{ "PCRE2_INFO_HEAPLIMIT", info_heaplimit },
};

// What this file uses of C and of base. The functions of pcre2 have the
// suffix of the width of a code unit, which the macros of pcre2.h add in C.
pub const c = struct {
    const CompileContext = common.Opaque("pcre2_compile_context_8");
    const GeneralContext = common.Opaque("pcre2_general_context_8");
    const MatchContext = common.Opaque("pcre2_match_context_8");
    const Finalizer = fn (?*anyopaque, ?*anyopaque) callconv(.c) void;
    // A variable of the type of a finalizer
    const FinalizerVar = common.Opaque("GC_finalization_proc");

    pub extern fn pcre2_compile_8(pattern: [*]const u8, len: usize, options: u32, err: *c_int, err_offset: *usize, context: ?*CompileContext) ?*Code;
    pub extern fn pcre2_jit_compile_8(code: *Code, options: u32) c_int;
    pub extern fn pcre2_code_free_8(code: ?*Code) void;
    pub extern fn pcre2_get_error_message_8(err: c_int, buf: [*]u8, size: usize) c_int;
    pub extern fn pcre2_pattern_info_8(code: *const Code, what: u32, where: *anyopaque) c_int;
    pub extern fn pcre2_match_data_create_8(groups: u32, context: ?*GeneralContext) ?*MatchData;
    pub extern fn pcre2_match_data_free_8(data: ?*MatchData) void;
    pub extern fn pcre2_match_8(code: *const Code, subject: [*]const u8, len: usize, start: usize, options: u32, data: *MatchData, context: ?*MatchContext) c_int;
    pub extern fn pcre2_get_ovector_pointer_8(data: *MatchData) [*]usize;

    pub extern fn GC_register_finalizer_no_order(obj: *anyopaque, f: ?*const Finalizer, data: ?*anyopaque, old: ?*FinalizerVar, old_data: ?*?*anyopaque) void;
    pub extern fn realloc(ptr: ?*anyopaque, size: usize) ?*anyopaque;
    pub extern fn free(ptr: ?*anyopaque) void;

    pub extern fn actStrFlatten(s: *Str) *Str;
    pub extern fn actStrRead(s: *Str, copy: *volatile ?[*]u8) [*]const u8;
    pub extern fn actStrFromCStringLengthCopy(s: [*]const c_char, nbytes: i64) *Str;
    pub extern fn @"$byte_no"(s: *Str, i: i64) i64;
    pub extern fn @"$char_no"(s: *Str, i: i64) i64;
    pub extern fn B_listD_new(capacity: i64) *List;
    pub extern fn B_list_base_append(list: *ListBase, elem: Word) ?*NoneType;
    pub extern fn B_dictG_new(hashwit: *Hashable, wit: ?*common.Iterable, iterable: Word) *Dict;
    pub extern fn B_dict_base_setitem(dict: *DictBase, key: Word, value: Word) ?*NoneType;
    pub extern var B_HashableD_strG_witness: *HashableStr;
    pub extern fn stdQ_reQ_MatchG_new(pattern: *Str, string: *Str, start_pos: i64, end_pos: i64, group: *List, named_group: *Dict) *Match;
};

const ListBase = common.Opaque("struct B_list_base");
const HashableStr = common.Opaque("struct B_HashableD_str");

fn extInit() callconv(.c) void {}

// Compiled code //////////////////////////////////////////////////////////////

const Code = opaque {
    pub const c_name = "pcre2_code_8";

    fn compile(pattern: *Str) *Code {
        var err: c_int = undefined;
        var offset: usize = undefined;
        var copy: ?[*]u8 = null;
        const code = c.pcre2_compile_8(c.actStrRead(pattern, &copy), @intCast(pattern.nbytes), utf, &err, &offset, null);
        c.free(copy);
        return code orelse {
            var message: [256]u8 = undefined;
            _ = c.pcre2_get_error_message_8(err, &message, message.len);
            common.raiseValueError(common.c.@"$FORMAT"("regex compilation failed at offset %zu: %s", offset, &message));
        };
    }

    // Compiles code to machine code as well. JIT counts match limits
    // differently and ignores heap and depth limits, so a pattern that sets
    // a limit stays with the interpreter. So does a pattern that JIT does
    // not support, or any where no executable memory is available:
    // pcre2_match uses the machine code only when there is some.
    fn compileJit(code: *Code) void {
        for ([_]u32{ info_matchlimit, info_heaplimit, info_depthlimit }) |limit|
            if (code.info(u32, limit) != null) return;
        _ = c.pcre2_jit_compile_8(code, jit_complete);
    }

    fn free(code: *Code) void {
        c.pcre2_code_free_8(code);
    }

    // What pcre2_pattern_info tells, or null for a limit that is not set
    fn info(code: *const Code, comptime T: type, what: u32) ?T {
        var value: T = undefined;
        return if (c.pcre2_pattern_info_8(code, what, @ptrCast(&value)) == 0) value else null;
    }
};

// One match //////////////////////////////////////////////////////////////////

// The bytes of the subject that a group matched
const Span = extern struct {
    start: usize,
    end: usize,

    // The substring of the subject, None for a group that did not match
    fn str(span: Span, subject: []const u8) ?*Str {
        if (span.start == unset or span.end == unset) return null;
        return newStr(subject[span.start..span.end]);
    }
};

fn newStr(s: []const u8) *Str {
    return c.actStrFromCStringLengthCopy(@ptrCast(s.ptr), @intCast(s.len));
}

fn flat(s: *Str) *Str {
    return if (s.bytes != null) s else c.actStrFlatten(s);
}

// The bytes of s, which is flat
fn bytesOf(s: *Str) []const u8 {
    return s.bytes.?[0..@intCast(s.nbytes)];
}

// Whether a substring of subject, valid UTF-8, may start or end at offset.
// Those of a match do, unless the pattern uses \C, which matches one byte.
fn isBoundary(subject: []const u8, offset: usize) bool {
    return offset == subject.len or subject[offset] & 0xC0 != 0x80;
}

const MatchData = opaque {
    pub const c_name = "pcre2_match_data_8";

    // For matches with code
    fn create(code: *const Code) *MatchData {
        const groups = code.info(u32, info_capturecount).?;
        return c.pcre2_match_data_create_8(groups + 1, null) orelse common.raiseNoMemory();
    }

    // Matches subject from start, a character boundary, and gives the spans
    // of the whole match and of the groups up to the last one that matched,
    // or null if there is no match.
    //
    // An Acton str is valid UTF-8, and checking the rest of the subject on
    // every call would make repeated searches quadratic. The spans are
    // checked, as \C may split a character.
    fn match(data: *MatchData, code: *const Code, subject: []const u8, start: usize) ?[]const Span {
        var rc = c.pcre2_match_8(code, subject.ptr, subject.len, start, no_utf_check, data, null);
        // The default JIT stack lives on the machine stack of the calling
        // thread. A pattern that needs more space can still run with the
        // interpreter.
        if (rc == error_jit_stacklimit)
            rc = c.pcre2_match_8(code, subject.ptr, subject.len, start, no_utf_check | no_jit, data, null);
        if (rc == error_nomatch) return null;
        if (rc == error_nomemory) common.raiseNoMemory();
        if (rc < 0) common.raiseRuntimeError(common.c.@"$FORMAT"("PCRE2 matching error: %d", rc));
        if (rc == 0) common.raise(&common.c.B_RuntimeErrorG_methods.class, "ovector was not big enough for all captured substrings");

        const spans = @as([*]const Span, @ptrCast(c.pcre2_get_ovector_pointer_8(data)))[0..@intCast(rc)];
        // A subroutine using \K inside an assertion can produce a reversed or
        // backward whole-match span on older PCRE2 versions. It cannot be used
        // for forward scanning or replacement. Captures may precede group 0.
        if (spans[0].start < start or spans[0].end < spans[0].start)
            common.raise(&common.c.B_ValueErrorG_methods.class, "matched substring starts before the search position or ends before it starts");
        // This also checks named groups and captures that count and replace
        // do not otherwise use
        for (spans) |span| {
            if (span.start == unset or span.end == unset) continue;
            if (!isBoundary(subject, span.start) or !isBoundary(subject, span.end))
                common.raise(&common.c.B_ValueErrorG_methods.class, "matched substring starts or ends inside a character");
        }
        return spans;
    }
};

// The byte offset of start_pos, the index of a char, in text
fn startOffset(text: *Str, start_pos: i64) usize {
    if (start_pos < 0) common.raise(&common.c.B_ValueErrorG_methods.class, "PCRE2 matching failed: negative start_pos");
    if (start_pos > text.nchars) common.raise(&common.c.B_ValueErrorG_methods.class, "start position is greater than string length");
    return @intCast(c.@"$byte_no"(text, start_pos));
}

// A search for one match
const Search = struct {
    code: *const Code,
    pattern: *Str,
    // Flat
    text: *Str,
    start: usize,
    data: ?*MatchData = null,
    result: ?*Match = null,

    // Finds the match, and gives the exception if that raises
    fn run(s: *Search) ?*Exception {
        const raised = common.catching(s, find);
        c.pcre2_match_data_free_8(s.data);
        return raised;
    }

    fn find(s: *Search) void {
        const data = MatchData.create(s.code);
        s.data = data;
        const subject = bytesOf(s.text);
        const spans = data.match(s.code, subject, s.start) orelse return;

        const groups = c.B_listD_new(@intCast(spans.len));
        for (spans) |span| _ = c.B_list_base_append(@ptrCast(groups), span.str(subject));

        const named = c.B_dictG_new(@ptrCast(@alignCast(c.B_HashableD_strG_witness)), null, null);
        const names = s.code.info(u32, info_namecount).?;
        if (names > 0) {
            const size = s.code.info(u32, info_nameentrysize).?;
            var entry = s.code.info([*]const u8, info_nametable).?;
            for (0..names) |_| {
                // The number of the group in two bytes, then its name, with
                // zero bytes after it up to the size of an entry
                const n = std.mem.readInt(u16, entry[0..2], .big);
                const name = std.mem.sliceTo(entry[2..size], 0);
                const value = if (n < spans.len) spans[n].str(subject) else null;
                _ = c.B_dict_base_setitem(@ptrCast(named), newStr(name), value);
                entry += size;
            }
        }

        const start = c.@"$char_no"(s.text, @intCast(spans[0].start));
        const end = c.@"$char_no"(s.text, @intCast(spans[0].end));
        s.result = c.stdQ_reQ_MatchG_new(s.pattern, s.text, start, end, groups, named);
    }
};

// All matches ////////////////////////////////////////////////////////////////

// Counts or replaces the matches that Pattern.matches finds, with byte offsets
// throughout. The replaced text is built on malloc and copied into the result
// once it is complete.
const Scan = struct {
    code: *const Code,
    // Flat, as the result can be text itself
    text: *Str,
    // null to count only
    replacement: ?*Str = null,
    data: ?*MatchData = null,
    // The bytes of the replacement, if it is a node
    copy: ?[*]u8 = null,
    // The text up to the last match, replaced: len bytes of room for size
    out: ?[*]u8 = null,
    len: usize = 0,
    size: usize = 0,
    count: i64 = 0,
    result: ?*Str = null,

    fn run(s: *Scan) void {
        const raised = common.catching(s, scan);
        c.pcre2_match_data_free_8(s.data);
        c.free(s.copy);
        c.free(s.out);
        common.reachable(s.replacement);
        if (raised) |e| common.c.@"$RAISE"(e);
    }

    fn scan(s: *Scan) void {
        const data = MatchData.create(s.code);
        s.data = data;
        const subject = bytesOf(s.text);
        const replacement = if (s.replacement) |r| c.actStrRead(r, &s.copy)[0..@intCast(r.nbytes)] else null;
        var pos: usize = 0;
        var copied: usize = 0;
        while (pos < subject.len) {
            const span = (data.match(s.code, subject, pos) orelse break)[0];
            s.count += 1;
            if (replacement) |r| {
                s.append(subject[copied..span.start]);
                s.append(r);
                copied = span.end;
            }
            pos = span.end;
            if (span.start == span.end) {
                if (pos == subject.len) break;
                // Step over one whole character after an empty match
                pos += 1;
                while (!isBoundary(subject, pos)) pos += 1;
            }
        }
        if (replacement == null) return;
        if (s.count == 0) {
            s.result = s.text;
        } else {
            s.append(subject[copied..]);
            s.result = newStr(s.out.?[0..s.len]);
        }
    }

    fn append(s: *Scan, part: []const u8) void {
        const needed = s.len + part.len;
        if (s.out == null or needed > s.size) {
            const size = @max(256, needed, s.size * 2);
            s.out = @ptrCast(c.realloc(s.out, size) orelse common.raiseNoMemory());
            s.size = size;
        }
        @memcpy(s.out.?[s.len..needed], part);
        s.len = needed;
    }
};

// struct stdQ_reQ_Pattern in the generated re.h
pub const Pattern = extern struct {
    class: *Class,
    pattern: *Str,
    _code: ?*Code,

    pub const c_name = "struct stdQ_reQ_Pattern";

    fn finalize(_: ?*anyopaque, code: ?*anyopaque) callconv(.c) void {
        c.pcre2_code_free_8(@ptrCast(code));
    }

    // Frees _code with self
    pub fn _register_finalizer(self: *Pattern) callconv(.c) ?*NoneType {
        c.GC_register_finalizer_no_order(self, finalize, self._code, null, null);
        return null;
    }

    // The code of self, compiled again if a restore left _code None
    fn compiled(self: *Pattern) *Code {
        if (@atomicLoad(?*Code, &self._code, .acquire)) |code| return code;
        const fresh = Code.compile(self.pattern);
        fresh.compileJit();
        // No write barrier: the code is on malloc
        if (@cmpxchgStrong(?*Code, &self._code, null, fresh, .acq_rel, .acquire)) |published| {
            fresh.free();
            return published.?;
        }
        _ = _register_finalizer(self);
        return fresh;
    }

    pub fn _match(self: *Pattern, string: *Str, start_pos: i64) callconv(.c) ?*Match {
        const text = flat(string);
        const start = startOffset(text, start_pos);
        var s: Search = .{ .code = self.compiled(), .pattern = self.pattern, .text = text, .start = start };
        const raised = s.run();
        common.reachable(self);
        if (raised) |e| common.c.@"$RAISE"(e);
        return s.result;
    }

    pub fn count(self: *Pattern, string: *Str) callconv(.c) i64 {
        var s: Scan = .{ .code = self.compiled(), .text = flat(string) };
        s.run();
        common.reachable(self);
        return s.count;
    }

    pub fn replace(self: *Pattern, string: *Str, replacement: *Str) callconv(.c) *Str {
        var s: Scan = .{ .code = self.compiled(), .text = flat(string), .replacement = replacement };
        s.run();
        common.reachable(self);
        return s.result.?;
    }
};

pub fn _compile(pattern: *Str) callconv(.c) *anyopaque {
    const code = Code.compile(pattern);
    code.compileJit();
    return code;
}

pub fn _match(pattern: *Str, string: *Str, start_pos: i64) callconv(.c) ?*Match {
    const text = flat(string);
    const start = startOffset(text, start_pos);
    const code = Code.compile(pattern);
    var s: Search = .{ .code = code, .pattern = pattern, .text = text, .start = start };
    const raised = s.run();
    code.free();
    if (raised) |e| common.c.@"$RAISE"(e);
    return s.result;
}

pub fn _flat(s: *Str) callconv(.c) *Str {
    return flat(s);
}

pub const c_exports = .{
    .{ "stdQ_reQ___ext_init__", &extInit },
    .{ "stdQ_reQ__compile", &_compile },
    .{ "stdQ_reQ__match", &_match },
    .{ "stdQ_reQ__flat", &_flat },
    .{ "stdQ_reQ_PatternD__register_finalizer", &Pattern._register_finalizer },
    .{ "stdQ_reQ_PatternD__match", &Pattern._match },
    .{ "stdQ_reQ_PatternD_count", &Pattern.count },
    .{ "stdQ_reQ_PatternD_replace", &Pattern.replace },
};
