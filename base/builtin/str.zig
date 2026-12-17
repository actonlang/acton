// str, bytes and bytearray methods written in Zig, so that the vector loops of
// str_simd.zig are inlined into them. The structs and functions of the C
// runtime that they use are declared here. unfilled and tuple3 allocate new
// objects as the macros of str.c and tuple.h do.
//
// A raise longjmps out of the Zig frames that called it. Zig knows nothing of
// that, so no defer or errdefer may wait in a function that can raise.

const std = @import("std");
const simd = @import("str_simd.zig");

const Class = opaque {};
const Exception = opaque {};

// struct B_tuple in tuple.h, whose components follow size
const Tuple = extern struct {
    class: *Class,
    size: c_int,
    components: [0]*anyopaque,
};

// struct B_str in str.h
const Str = extern struct {
    class: *Class,
    nbytes: i64,
    nchars: i64,
    // nbytes bytes of UTF-8, or null in a node
    bytes: ?[*]u8,
    // In a header whose bytes lie elsewhere, the block that they lie in, or
    // null for permanent storage. A block's header ends before it.
    base: ?*Str,
};

// struct B_bytes in str.h
const Bytes = extern struct {
    class: *Class,
    nbytes: i64,
    // as in a Str
    bytes: ?[*]u8,
    base: ?*Bytes,
};

// struct B_bytearray in str.h
const Bytearray = extern struct {
    class: *Class,
    nbytes: i64,
    str: [*]u8,
    capacity: i64,
};

// struct B_slice in slice.h
const Slice = extern struct {
    class: *anyopaque,
    start: ?*i64,
    stop: ?*i64,
    step: ?*i64,
};

// struct B_int in int.h
const Int = extern struct {
    class: *Class,
    val: i64,
};

// struct B_bool in bool.h
const Bool = extern struct {
    class: *Class,
    val: bool,
};

// struct B_list_base in list.h, which B_list shares
const List = extern struct {
    class: *Class,
    data: ?[*]*anyopaque,
    length: i64,
    capacity: i64,
};

// The start of utf8proc_property_t in utf8proc.h
const Utf8procProperty = extern struct {
    category: i16,
    combining_class: i16,
    bidi_class: i16,
};

// MAX_STR_LEN in str.h
const max_str_len: i64 = std.math.maxInt(i64) / 8;

// The one-char strs of the ASCII chars, the empty str and the empty bytes
extern var ascii_char_strs: [128]Str;
extern var null_struct: Str;
extern var null_bytes_struct: Bytes;

extern var B_str_too_long_error: Exception;
extern var B_str_empty_separator_error: Exception;
extern var B_str_invalid_center_fill_error: Exception;
extern var B_str_invalid_ljust_fill_error: Exception;
extern var B_str_invalid_rjust_fill_error: Exception;
extern var B_str_expandtabs_too_long_error: Exception;
extern var B_str_invalid_bytes_center_fill_error: Exception;
extern var B_str_invalid_bytes_ljust_fill_error: Exception;
extern var B_str_invalid_bytearray_center_fill_error: Exception;
extern var B_str_invalid_bytearray_ljust_fill_error: Exception;
extern var B_str_odd_hex_length_error: Exception;
extern var B_str_invalid_hex_error: Exception;
extern var B_str_empty_bytes_separator_error: Exception;
extern var B_str_empty_bytearray_separator_error: Exception;
extern var B_str_allocation_failed_error: Exception;
extern var B_ShowD_strG_witness: *anyopaque;
extern var B_ShowD_bytesG_witness: *anyopaque;
extern var B_ShowD_bytearrayG_witness: *anyopaque;

// The classes of the objects that the methods make
extern var B_strG_methods: Class;
extern var B_bytesG_methods: Class;
extern var B_bytearrayG_methods: Class;
extern var B_tupleG_methods: Class;

extern fn @"$RAISE"(e: *Exception) noreturn;
extern fn acton_malloc(size: usize) ?*anyopaque;
extern fn acton_malloc_atomic(size: usize) ?*anyopaque;
extern fn str_new_view(methods: *const anyopaque, size: usize) *anyopaque;
extern fn normalize_slice(slc: *Slice, len: i64, slen: *i64, start: *i64, stop: *i64, step: *i64) void;
extern fn str_raise_index_error(i: i64) noreturn;
extern fn str_raise_key_error(show: *anyopaque, key: *anyopaque, message: [*:0]const u8) noreturn;
extern fn memchr(p: [*]const u8, c: c_int, n: usize) ?[*]const u8;
extern fn B_listD_new(capacity: i64) *List;
extern fn B_list_base_append(lst: *List, elem: *anyopaque) ?*anyopaque;
extern fn str_join_parts(wit: ?*anyopaque, iter: ?*anyopaque) *List;
extern fn utf8proc_get_property(cp: i32) *const Utf8procProperty;
extern fn utf8proc_toupper(cp: i32) i32;
extern fn utf8proc_tolower(cp: i32) i32;
extern fn utf8proc_totitle(cp: i32) i32;

// The bytes of s, a str, bytes or bytearray. A str or bytes that the
// functions here get is flat: its bytes field is not null.
inline fn bytesOf(s: anytype) [*]u8 {
    return if (@TypeOf(s.*) == Bytearray) s.str else s.bytes.?;
}

// The bytes of s, a str, bytes or bytearray, as a slice
inline fn data(s: anytype) []u8 {
    return bytesOf(s)[0..@intCast(s.nbytes)];
}

// Whether each char of s takes one byte: in a str if it is ASCII, and always
// in a bytes or bytearray, where every byte counts as a char
inline fn oneByteChars(s: anytype) bool {
    return @TypeOf(s.*) != Str or s.nchars == s.nbytes;
}

// The number of chars in s
inline fn length(s: anytype) i64 {
    return if (@TypeOf(s.*) == Str) s.nchars else s.nbytes;
}

// The data of a new str, bytes or bytearray, nbytes long with nothing after
// it, as alloc_data in str.c allocates it. alloc_data accepts a NULL for 0
// bytes, but the allocators Acton uses return NULL only when memory runs out,
// and the data pointer of the Zig types is never NULL.
inline fn allocData(nbytes: usize) [*]u8 {
    const p = acton_malloc_atomic(nbytes) orelse @"$RAISE"(&B_str_allocation_failed_error);
    return @ptrCast(p);
}

// The size of the header of a block, the one object of a str or bytes, whose
// data follows it: BLOCK_HEADER in str.c
const block_header = 32;

comptime {
    std.debug.assert(@offsetOf(Str, "base") == block_header);
    std.debug.assert(@offsetOf(Bytes, "base") < block_header);
}

// A slice of a str or bytes of at least this many bytes is a view, a header
// of its own over the bytes of the value sliced, and a shorter one a copy
const view_min = 128;

// The block that holds the bytes of s, a str or bytes: s itself when they
// follow its header, else its base, which is null for bytes in permanent
// storage. A block has no base field, so it is read only when the bytes lie
// elsewhere.
inline fn blockOf(s: anytype) ?@TypeOf(s) {
    if (bytesOf(s) == @as([*]u8, @ptrCast(s)) + block_header)
        return s;
    return s.base;
}

// A view of the chars of s, a str or bytes, from offset b to offset e, which
// hold nchars chars. Its base is s's block, so views never chain.
inline fn viewOf(s: anytype, b: usize, e: usize, nchars: i64) @TypeOf(s) {
    const T = @TypeOf(s.*);
    const methods: *const Class = if (T == Str) &B_strG_methods else &B_bytesG_methods;
    const res: *T = @ptrCast(@alignCast(str_new_view(methods, @sizeOf(T))));
    if (T == Str)
        res.nchars = nchars;
    res.nbytes = @intCast(e - b);
    res.bytes = bytesOf(s) + b;
    res.base = blockOf(s);
    return res;
}

// A new T of nchars chars in nbytes bytes, which the caller fills in. It is
// made as NEW_UNFILLED_STR, NEW_UNFILLED_BYTES and NEW_UNFILLED_BYTEARRAY in
// str.c make it: a str or bytes as one block from the pointer-free kind, a
// bytearray as a header from acton_malloc and its data, each with class
// stored before any other field, as acton_new stores it. Keep the two in
// step.
inline fn unfilled(comptime T: type, nchars: i64, nbytes: usize) *T {
    switch (T) {
        Str, Bytes => {
            const block = allocData(block_header + nbytes);
            const res: *T = @ptrCast(@alignCast(block));
            if (T == Str) {
                std.debug.assert(nbytes >= nchars);
                res.class = &B_strG_methods;
                res.nchars = nchars;
            } else {
                res.class = &B_bytesG_methods;
            }
            res.nbytes = @intCast(nbytes);
            res.bytes = block + block_header;
            return res;
        },
        Bytearray => {
            const res: *T = @ptrCast(@alignCast(acton_malloc(@sizeOf(T)).?));
            res.class = &B_bytearrayG_methods;
            res.capacity = @intCast(nbytes);
            res.nbytes = @intCast(nbytes);
            res.str = allocData(nbytes);
            return res;
        },
        else => comptime unreachable,
    }
}

// A new str of the ASCII chars of parts, one after the other
pub fn asciiStr(parts: []const []const u8) *Str {
    var n: usize = 0;
    for (parts) |p| n += p.len;
    const res = unfilled(Str, @intCast(n), n);
    var i: usize = 0;
    for (parts) |p| {
        @memcpy(bytesOf(res)[i..][0..p.len], p);
        i += p.len;
    }
    return res;
}

// A str of the ASCII chars of s, for an object in static memory, as
// STATIC_EXCEPTION in exceptions.h makes the str of its message
pub fn staticStr(comptime s: []const u8) Str {
    for (s) |c| if (c >= 0x80) @compileError("not ASCII: " ++ s);
    return .{ .class = &B_strG_methods, .nbytes = s.len, .nchars = s.len, .bytes = @constCast(s.ptr), .base = null };
}

// A new tuple of a, b and c, made as $NEWTUPLE in tuple.h makes it with
// acton_new and GC_I_NORMAL: from acton_malloc, with class stored before any
// other field. Keep the two in step
inline fn tuple3(a: *anyopaque, b: *anyopaque, c: *anyopaque) *Tuple {
    const t: *Tuple = @ptrCast(@alignCast(acton_malloc(@sizeOf(Tuple) + 3 * @sizeOf(*anyopaque)).?));
    t.class = &B_tupleG_methods;
    t.size = 3;
    const components: [*]*anyopaque = &t.components;
    components[0] = a;
    components[1] = b;
    components[2] = c;
    return t;
}

// The empty str or bytes, or a new empty bytearray, which can grow
inline fn empty(comptime T: type) *T {
    return switch (T) {
        Str => &null_struct,
        Bytes => &null_bytes_struct,
        Bytearray => unfilled(Bytearray, 0, 0),
        else => comptime unreachable,
    };
}

// MAX_LIST_LEN in list.h
const max_list_len: u64 = std.math.maxInt(i64) / 8;

// A new empty list with room for n items
inline fn newList(n: u64) *List {
    return B_listD_new(@intCast(@min(n, max_list_len)));
}

// The number of bytes of the char that starts with byte c
inline fn byteLength(c: u8) usize {
    if (c < 0x80)
        return 1;
    if (c < 0xe0)
        return 2;
    if (c < 0xf0)
        return 3;
    return 4;
}

// The offset in s of the char n chars after the char at offset b, or before
// it if n is negative. b is the offset of a char in s or the length of s, and
// so is the result.
inline fn skipChars(s: anytype, b: usize, n: i64) usize {
    if (oneByteChars(s))
        return @intCast(@as(i64, @intCast(b)) + n);
    const p = bytesOf(s);
    var i = b;
    if (n < 0) {
        for (0..@intCast(-n)) |_| {
            i -= 1;
            while (p[i] >> 6 == 2) i -= 1;
        }
        return i;
    }
    // A walk of a few chars costs less than the setup of the vector loop
    if (n < 8) {
        for (0..@intCast(n)) |_| i += byteLength(p[i]);
        return i;
    }
    return i + simd.skipChars(p + i, data(s).len - i, @intCast(n));
}

// The offset in s of the char n chars before offset b, which is the offset
// of a char in s or the length of s, as the result is, for walks back that
// can be long. The loops of getslice walk back with skipChars instead: with
// the vector walk inlined into them, their walks of a few chars slowed.
inline fn skipCharsBack(s: anytype, b: usize, n: u64) usize {
    if (oneByteChars(s))
        return b - n;
    return simd.skipCharsBack(bytesOf(s), b, n);
}

// The number of chars in s from offset b to offset e, both offsets of chars
// in s or its length
inline fn charsBetween(s: anytype, b: usize, e: usize) i64 {
    if (oneByteChars(s))
        return @intCast(e - b);
    return @intCast(simd.charStarts(bytesOf(s) + b, e - b));
}

// The offset in s of char i, 0 <= i <= length(s), counted from the nearer
// end of s
inline fn charOffset(s: anytype, i: i64) usize {
    const n = length(s);
    if (oneByteChars(s) or i <= n - i)
        return skipChars(s, 0, i);
    return skipCharsBack(s, data(s).len, @intCast(n - i));
}

// The offset in s of char j, i <= j <= length(s), given the offset b of char
// i, counted from b or back from the end of s, whichever is nearer
inline fn charOffsetAfter(s: anytype, b: usize, i: i64, j: i64) usize {
    const n = length(s);
    if (oneByteChars(s) or j - i <= n - j)
        return skipChars(s, b, j - i);
    return skipCharsBack(s, data(s).len, @intCast(n - j));
}

// The number of chars in s before offset b, the offset of a char in s or its
// length, counted from the nearer end of s
inline fn charIndex(s: anytype, b: usize) i64 {
    const len = data(s).len;
    if (b <= len - b)
        return charsBetween(s, 0, b);
    return length(s) - charsBetween(s, b, len);
}

// The str of the char at offset b in s
inline fn charAt(s: *const Str, b: usize) *Str {
    const c = bytesOf(s)[b];
    if (c < 0x80)
        return &ascii_char_strs[c];
    const n = byteLength(c);
    const res = unfilled(Str, 1, n);
    @memcpy(bytesOf(res)[0..n], bytesOf(s)[b..][0..n]);
    return res;
}

// A new str, bytes or bytearray of the nchars chars of s from offset b to
// offset e
inline fn copyPart(s: anytype, b: usize, e: usize, nchars: i64) @TypeOf(s) {
    const res = unfilled(@TypeOf(s.*), nchars, e - b);
    @memcpy(data(res), bytesOf(s)[b..e]);
    return res;
}

// s itself, or a copy of a bytearray, which can change, while a str or bytes
// never does
inline fn whole(s: anytype) @TypeOf(s) {
    return if (@TypeOf(s.*) == Bytearray) copyPart(s, 0, data(s).len, s.nbytes) else s;
}

// The part of s from offset b to offset e if that is all of s or nothing,
// which a str or bytes needs no copy for
inline fn allOrNothing(s: anytype, b: usize, e: usize) ?@TypeOf(s) {
    if (b == 0 and e == data(s).len)
        return whole(s);
    if (b == e)
        return empty(@TypeOf(s.*));
    return null;
}

// The chars of s from offset b to offset e, both offsets of chars in s or its
// length
inline fn part(s: anytype, b: usize, e: usize) @TypeOf(s) {
    return allOrNothing(s, b, e) orelse copyPart(s, b, e, charsBetween(s, b, e));
}

// part, for a part that is known to have nchars chars
inline fn partOf(s: anytype, b: usize, e: usize, nchars: i64) @TypeOf(s) {
    return allOrNothing(s, b, e) orelse copyPart(s, b, e, nchars);
}

// The bits that a continuation byte adds to a code point
inline fn contBits(c: u8) i32 {
    return c & 0x3f;
}

// The code point of the char of n bytes at p, in valid UTF-8
inline fn decode(p: [*]const u8, n: usize) i32 {
    const c: i32 = p[0];
    return switch (n) {
        1 => c,
        2 => ((c & 0x1f) << 6) | contBits(p[1]),
        3 => ((c & 0x0f) << 12) | (contBits(p[1]) << 6) | contBits(p[2]),
        else => ((c & 0x07) << 18) | (contBits(p[1]) << 12) | (contBits(p[2]) << 6) | contBits(p[3]),
    };
}

// utf8proc_category_t and utf8proc_bidi_class_t in utf8proc.h
const utf8proc_category_lu = 1;
const utf8proc_category_ll = 2;
const utf8proc_category_lt = 3;
const utf8proc_category_lo = 5;
const utf8proc_category_nd = 9;
const utf8proc_category_zs = 23;
const utf8proc_bidi_class_b = 16;
const utf8proc_bidi_class_ws = 18;

// Whether the char of n bytes at p is white space: in a str a space
// separator, or a paragraph separator, segment separator or white space in
// the classes of bidirectional text, and in bytes the ASCII white space
inline fn isSpace(comptime kind: simd.Kind, p: [*]const u8, n: usize) bool {
    if (n == 1)
        return simd.isAsciiSpace(p[0], kind);
    const prop = utf8proc_get_property(decode(p, n));
    return prop.category == utf8proc_category_zs or
        (prop.bidi_class >= utf8proc_bidi_class_b and prop.bidi_class <= utf8proc_bidi_class_ws);
}

// The part of s that find, count and the other search methods search, in
// chars. As for slices, a negative index counts from the end, and an index
// outside s is clamped to it. Omitted arguments come as 0 and the largest
// int64. null if start is beyond the end of s. end can be before start.
const Range = struct { start: i64, end: i64 };

inline fn searchRange(s: anytype, start: i64, end: i64) ?Range {
    const n = length(s);
    if (start > n)
        return null;
    const st = if (start < 0) start + n else start;
    var en = end;
    if (en > n) {
        en = n;
    } else if (en < 0) {
        en += n;
    }
    return .{ .start = @max(st, 0), .end = @max(en, 0) };
}

// The offsets in s of the chars at r.start and r.end, r.start <= r.end. The
// end is most often the end of s, which takes no walk.
inline fn byteRange(s: anytype, r: Range) [2]usize {
    const b = charOffset(s, r.start);
    return .{ b, charOffsetAfter(s, b, r.start, r.end) };
}

// The offset in text of the first byte c
inline fn findByte(text: []const u8, c: u8) ?usize {
    const found = memchr(text.ptr, c, text.len) orelse return null;
    return @intFromPtr(found) - @intFromPtr(text.ptr);
}

// The longest skip in a skip table. A skip shorter than the algorithm allows
// only checks more windows, so a pattern longer than this is still found.
const max_skip = std.math.maxInt(u16);

// A pattern prepared for the Boyer-Moore-Horspool algorithm. The skip table
// depends only on the pattern, so a search for every occurrence builds it
// once and hands it to each search. A pattern of one byte is found with
// memchr and needs no table.
const Bmh = struct {
    // Aligned, so that it is filled with a few aligned vector stores
    skip: [256]u16 align(16),
    pat: []const u8,

    inline fn init(self: *Bmh, pat: []const u8) void {
        self.pat = pat;
        if (pat.len < 2)
            return;
        self.skip = @splat(@min(pat.len, max_skip));
        for (pat[0 .. pat.len - 1], 0..) |c, i|
            self.skip[c] = @min(pat.len - 1 - i, max_skip);
    }

    // The offset in text of the first occurrence of the pattern
    inline fn search(self: *const Bmh, text: []const u8) ?usize {
        const m = self.pat.len;
        if (m > text.len)
            return null;
        if (m == 0)
            return 0;
        if (m == 1)
            return findByte(text, self.pat[0]);
        return self.searchWindows(text);
    }

    // The number of occurrences of the pattern in text that do not overlap,
    // for a pattern that is not empty
    fn count(self: *const Bmh, text: []const u8) usize {
        const m = self.pat.len;
        if (m == 1)
            return simd.countByte(text.ptr, text.len, self.pat[0]);
        var n: usize = 0;
        var t = text;
        while (self.search(t)) |i| {
            n += 1;
            t = t[i + m ..];
        }
        return n;
    }

    // The search for a pattern of two bytes or more in a text that is not
    // shorter. The last byte of the window decides if the rest is compared,
    // and how far the window moves.
    fn searchWindows(self: *const Bmh, text: []const u8) ?usize {
        const pat = self.pat;
        const m = pat.len;
        const last = pat[m - 1];
        var k = m - 1;
        while (k < text.len) : (k += self.skip[text[k]]) {
            if (text[k] == last and std.mem.eql(u8, text[k + 1 - m .. k], pat[0 .. m - 1]))
                return k + 1 - m;
        }
        return null;
    }
};

// The offset in text of the first occurrence of pat
inline fn search(text: []const u8, pat: []const u8) ?usize {
    var b: Bmh = undefined;
    b.init(pat);
    return b.search(text);
}

// The offset in text of the last occurrence of pat. The window moves from
// the end of text towards its start. The byte where it starts decides how
// far: to the first byte of pat after pat[0] that equals it, or past it if
// none does.
fn rsearch(text: []const u8, pat: []const u8) ?usize {
    const m = pat.len;
    if (m > text.len)
        return null;
    if (m == 0)
        return text.len;
    if (m == 1) {
        var k = text.len;
        while (k > 0) {
            k -= 1;
            if (text[k] == pat[0])
                return k;
        }
        return null;
    }
    var skip: [256]u16 align(16) = @splat(@min(m, max_skip));
    var i = m - 1;
    while (i > 0) : (i -= 1)
        skip[pat[i]] = @min(i, max_skip);
    var k = text.len - m;
    while (true) {
        if (text[k] == pat[0] and std.mem.eql(u8, text[k + 1 ..][0 .. m - 1], pat[1..]))
            return k;
        const d = skip[text[k]];
        if (d > k)
            return null;
        k -= d;
    }
}

// The number of times that replace and split work at most. A negative number,
// like none, sets no limit.
inline fn limitOf(n: ?*Int) i64 {
    const limit = if (n) |k| k.val else -1;
    return if (limit < 0) std.math.maxInt(i64) else limit;
}

export fn B_str_getitem(s: *Str, i: i64) callconv(.c) *Str {
    // A negative index counts from the end
    const ix = if (i < 0) i + s.nchars else i;
    if (ix < 0 or ix >= s.nchars)
        str_raise_index_error(i);
    return charAt(s, charOffset(s, ix));
}

export fn B_str_contains(s: *Str, sub: *Str) callconv(.c) bool {
    return search(data(s), data(sub)) != null;
}

// The chars that strip, lstrip and rstrip remove: the ones of one byte in a
// set of bits, and the others, which only a str has, by comparison with the
// chars of the str that gives them
const CharSet = struct {
    bits: [2]u128,
    // The chars of the str, when some of them take more than one byte
    others: []const u8,

    fn init(cs: anytype) CharSet {
        var set = CharSet{ .bits = .{ 0, 0 }, .others = &.{} };
        for (data(cs)) |c|
            set.bits[c >> 7] |= @as(u128, 1) << @intCast(c & 0x7f);
        if (!oneByteChars(cs))
            set.others = data(cs);
        return set;
    }

    // Whether the char of n bytes at p is in the set
    inline fn has(self: *const CharSet, p: [*]const u8, n: usize) bool {
        if (n == 1)
            return (self.bits[p[0] >> 7] >> @intCast(p[0] & 0x7f)) & 1 != 0;
        const o = self.others;
        var i: usize = 0;
        while (i < o.len) {
            const m = byteLength(o[i]);
            if (m == n and std.mem.eql(u8, o[i..][0..m], p[0..n]))
                return true;
            i += m;
        }
        return false;
    }
};

// What strip, lstrip and rstrip remove when they are given no chars
const whitespace: CharSet = blk: {
    var set = CharSet{ .bits = .{ 0, 0 }, .others = &.{} };
    for (" \t\n\r\x0b\x0c") |c|
        set.bits[0] |= @as(u128, 1) << c;
    break :blk set;
};

// setBytes for more than 16 bytes, with stores of 16 bytes, the last one
// overlapping the one before. A call of memset costs more for the short runs
// of pads, but less for runs of more than 256 bytes. The loop stays out of
// the callers.
noinline fn setLong(out: []u8, c: u8) void {
    if (out.len > 256) {
        @memset(out, c);
        return;
    }
    const w: @Vector(16, u8) = @splat(c);
    const p = out.ptr;
    var i: usize = 0;
    while (out.len - i > 16) : (i += 16)
        @as(*align(1) @Vector(16, u8), @ptrCast(p + i)).* = w;
    @as(*align(1) @Vector(16, u8), @ptrCast(p + out.len - 16)).* = w;
}

// Sets the bytes of out to c
inline fn setBytes(out: []u8, c: u8) void {
    const n = out.len;
    if (n > 16)
        return setLong(out, c);
    // Two stores that overlap set from one to two times their size. Each
    // byte of v is c, so the byte order does not matter.
    const v = @as(u64, c) * 0x0101010101010101;
    const p = out.ptr;
    if (n >= 8) {
        @as(*align(1) u64, @ptrCast(p)).* = v;
        @as(*align(1) u64, @ptrCast(p + n - 8)).* = v;
    } else if (n >= 4) {
        @as(*align(1) u32, @ptrCast(p)).* = @truncate(v);
        @as(*align(1) u32, @ptrCast(p + n - 4)).* = @truncate(v);
    } else if (n >= 2) {
        @as(*align(1) u16, @ptrCast(p)).* = @truncate(v);
        @as(*align(1) u16, @ptrCast(p + n - 2)).* = @truncate(v);
    } else if (n == 1) {
        p[0] = c;
    }
}

// Fills out with copies of the m bytes of fill
inline fn fillCopies(comptime m: usize, out: []u8, fill: []const u8) void {
    const f = fill[0..m].*;
    var i: usize = 0;
    while (i < out.len) : (i += m)
        out[i..][0..m].* = f;
}

// fillWith for a char of two bytes or more. Its loops stay out of the
// callers, which have less to save and restore for the fill of one byte.
noinline fn fillChars(out: []u8, fill: []const u8) void {
    switch (fill.len) {
        2 => fillCopies(2, out, fill),
        3 => fillCopies(3, out, fill),
        else => fillCopies(4, out, fill),
    }
}

// Fills out with copies of the char fill, which fit in it exactly
inline fn fillWith(out: []u8, fill: []const u8) void {
    if (fill.len == 1)
        return setBytes(out, fill[0]);
    fillChars(out, fill);
}

// The case mappings of utf8proc, which map a char to one char
const CaseMap = enum { upper, lower, title };

inline fn mapCase(comptime m: CaseMap, cp: i32) i32 {
    return switch (m) {
        .upper => utf8proc_toupper(cp),
        .lower => utf8proc_tolower(cp),
        .title => utf8proc_totitle(cp),
    };
}

// The first ASCII letter that m changes: 'a' for upper and title case, 'A'
// for lower case. m changes the 26 letters from it and no other ASCII char.
inline fn changesFrom(comptime m: CaseMap) u8 {
    return if (m == .lower) 'A' else 'a';
}

inline fn mapAscii(comptime m: CaseMap, c: u8) u8 {
    return if (simd.isLetterFrom(c, changesFrom(m))) c ^ 0x20 else c;
}

// The number of bytes of code point cp in UTF-8
inline fn encodedLength(cp: i32) usize {
    if (cp < 0x80)
        return 1;
    if (cp < 0x800)
        return 2;
    if (cp < 0x10000)
        return 3;
    return 4;
}

// Writes code point cp in UTF-8 at out and returns the number of bytes
inline fn encode(cp: i32, out: [*]u8) usize {
    const c: u32 = @intCast(cp);
    if (c < 0x80) {
        out[0] = @intCast(c);
        return 1;
    }
    if (c < 0x800) {
        out[0] = @intCast(0xc0 | (c >> 6));
        out[1] = @intCast(0x80 | (c & 0x3f));
        return 2;
    }
    if (c < 0x10000) {
        out[0] = @intCast(0xe0 | (c >> 12));
        out[1] = @intCast(0x80 | ((c >> 6) & 0x3f));
        out[2] = @intCast(0x80 | (c & 0x3f));
        return 3;
    }
    out[0] = @intCast(0xf0 | (c >> 18));
    out[1] = @intCast(0x80 | ((c >> 12) & 0x3f));
    out[2] = @intCast(0x80 | ((c >> 6) & 0x3f));
    out[3] = @intCast(0x80 | (c & 0x3f));
    return 4;
}

const Mapped = struct { nbytes: usize, changed: bool };

// The chars of s from offset b on, mapped by m: the number of bytes they take
// and whether any of them changes, and when write is true the chars, written
// at out
inline fn mapRest(comptime write: bool, comptime m: CaseMap, s: *const Str, b: usize, out: [*]u8) Mapped {
    const p = bytesOf(s);
    const len = data(s).len;
    var i = b;
    var o: usize = 0;
    var changed = false;
    while (i < len) {
        const c = p[i];
        if (c < 0x80) {
            const d = mapAscii(m, c);
            if (write) {
                out[o] = d;
            } else {
                changed = changed or d != c;
            }
            i += 1;
            o += 1;
            continue;
        }
        const n = byteLength(c);
        const cp = decode(p + i, n);
        const d = mapCase(m, cp);
        if (write) {
            o += encode(d, out + o);
        } else {
            changed = changed or d != cp;
            o += encodedLength(d);
        }
        i += n;
    }
    return .{ .nbytes = o, .changed = changed };
}

// s with its first char mapped by first and the others by rest, or s itself
// when no char changes. k is the offset of the first char that rest maps. A
// mapping can change the number of bytes of a char, so the result is measured
// before it is written.
fn mapUtf8(s: *Str, k: usize, comptime first: CaseMap, comptime rest: CaseMap) *Str {
    var size = Mapped{ .nbytes = 0, .changed = false };
    var cp: i32 = 0;
    var d: i32 = 0;
    if (k > 0) {
        cp = decode(bytesOf(s), k);
        d = mapCase(first, cp);
        size = .{ .nbytes = encodedLength(d), .changed = d != cp };
    }
    const r = mapRest(false, rest, s, k, undefined);
    if (!size.changed and !r.changed)
        return s;
    const nbytes = size.nbytes + r.nbytes;
    if (nbytes > max_str_len)
        @"$RAISE"(&B_str_too_long_error);
    const res = unfilled(Str, s.nchars, nbytes);
    const o = if (k > 0) encode(d, bytesOf(res)) else 0;
    _ = mapRest(true, rest, s, k, bytesOf(res) + o);
    return res;
}

// The category of the char of n bytes at p, which is not ASCII
inline fn category(p: [*]const u8, n: usize) i16 {
    return utf8proc_get_property(decode(p, n)).category;
}

const CharClass = simd.CharClass;

// Whether the char of n bytes at p in a str is in class
inline fn inClass(comptime class: CharClass, p: [*]const u8, n: usize) bool {
    if (n == 1)
        return simd.byteInClass(p[0], class, .str);
    if (class == .space)
        return isSpace(.str, p, n);
    const cat = category(p, n);
    return switch (class) {
        .alnum => (cat >= utf8proc_category_lu and cat <= utf8proc_category_lo) or cat == utf8proc_category_nd,
        .alpha => cat >= utf8proc_category_lu and cat <= utf8proc_category_lo,
        .decimal => cat == utf8proc_category_nd,
        // The categories before the separators: letters, marks, numbers,
        // punctuation, symbols and unassigned code points
        .printable => cat < utf8proc_category_zs,
        .space => unreachable,
    };
}

// The case of a char: upper case or title case, lower case, or neither
const Case = enum { upper, lower, none };

inline fn caseOf(p: [*]const u8, n: usize) Case {
    if (n == 1) {
        if (simd.isLetterFrom(p[0], 'A'))
            return .upper;
        if (simd.isLetterFrom(p[0], 'a'))
            return .lower;
        return .none;
    }
    const cat = category(p, n);
    if (cat == utf8proc_category_lu or cat == utf8proc_category_lt)
        return .upper;
    if (cat == utf8proc_category_ll)
        return .lower;
    return .none;
}

// The methods that str, bytes and bytearray have in common, written once and
// compiled for each of the types T. Every pub fn is exported for each type by
// the name it has in C: find as B_strD_find, B_bytesD_find and
// B_bytearrayD_find.
fn Methods(comptime T: type) type {
    return struct {
        const kind: simd.Kind = if (T == Str) .str else .bytes;

        // The errors that name the type in their message
        const errors = switch (T) {
            Str => .{
                .separator = &B_str_empty_separator_error,
                .center = &B_str_invalid_center_fill_error,
                .ljust = &B_str_invalid_ljust_fill_error,
            },
            Bytes => .{
                .separator = &B_str_empty_bytes_separator_error,
                .center = &B_str_invalid_bytes_center_fill_error,
                .ljust = &B_str_invalid_bytes_ljust_fill_error,
            },
            Bytearray => .{
                .separator = &B_str_empty_bytearray_separator_error,
                .center = &B_str_invalid_bytearray_center_fill_error,
                .ljust = &B_str_invalid_bytearray_ljust_fill_error,
            },
            else => unreachable,
        };

        // The KeyError of index and rindex shows the key with the Show witness
        // of T, and the message of rindex names the type
        const key_error = switch (T) {
            Str => .{
                .show = &B_ShowD_strG_witness,
                .rindex = "rindex: substring not found",
            },
            Bytes => .{
                .show = &B_ShowD_bytesG_witness,
                .rindex = "rindex for bytes: substring not found",
            },
            Bytearray => .{
                .show = &B_ShowD_bytearrayG_witness,
                .rindex = "rindex for bytearray: substring not found",
            },
            else => unreachable,
        };

        // The index of the char at offset m in s, from b to e, the offsets
        // of the chars at r.start and r.end, counted from the nearer of them
        inline fn matchIndex(s: *T, r: Range, b: usize, e: usize, m: usize) i64 {
            if (m - b <= e - m)
                return r.start + charsBetween(s, b, m);
            return r.end - charsBetween(s, m, e);
        }

        pub fn find(s: *T, sub: *T, start: i64, end: i64) callconv(.c) i64 {
            const r = searchRange(s, start, end) orelse return -1;
            if (r.end < r.start)
                return -1;
            const b, const e = byteRange(s, r);
            const n = search(bytesOf(s)[b..e], data(sub)) orelse return -1;
            return matchIndex(s, r, b, e, b + n);
        }

        pub fn rfind(s: *T, sub: *T, start: i64, end: i64) callconv(.c) i64 {
            const r = searchRange(s, start, end) orelse return -1;
            if (r.end < r.start)
                return -1;
            const b, const e = byteRange(s, r);
            const n = rsearch(bytesOf(s)[b..e], data(sub)) orelse return -1;
            return matchIndex(s, r, b, e, b + n);
        }

        pub fn index(s: *T, sub: *T, start: i64, end: i64) callconv(.c) i64 {
            const n = find(s, sub, start, end);
            if (n < 0)
                str_raise_key_error(key_error.show.*, sub, "index: substring not found");
            return n;
        }

        pub fn rindex(s: *T, sub: *T, start: i64, end: i64) callconv(.c) i64 {
            const n = rfind(s, sub, start, end);
            if (n < 0)
                str_raise_key_error(key_error.show.*, sub, key_error.rindex);
            return n;
        }

        // The number of occurrences of sub that do not overlap
        pub fn count(s: *T, sub: *T, start: i64, end: i64) callconv(.c) i64 {
            const r = searchRange(s, start, end) orelse return 0;
            // An empty sub occurs before every char and at the end
            if (sub.nbytes == 0)
                return @max(r.end - r.start + 1, 0);
            if (r.end <= r.start)
                return 0;
            const b, const e = byteRange(s, r);
            if (e - b < data(sub).len)
                return 0;
            var pat: Bmh = undefined;
            pat.init(data(sub));
            return @intCast(pat.count(bytesOf(s)[b..e]));
        }

        pub fn startswith(s: *T, sub: *T, start: i64, end: i64) callconv(.c) bool {
            const r = searchRange(s, start, end) orelse return false;
            if (r.end - r.start < length(sub))
                return false;
            const b = charOffset(s, r.start);
            const n = data(sub).len;
            return data(s).len - b >= n and std.mem.eql(u8, bytesOf(s)[b..][0..n], data(sub));
        }

        pub fn endswith(s: *T, sub: *T, start: i64, end: i64) callconv(.c) bool {
            const r = searchRange(s, start, end) orelse return false;
            if (r.end - r.start < length(sub))
                return false;
            const e = if (r.end == length(s)) data(s).len else skipCharsBack(s, data(s).len, @intCast(length(s) - r.end));
            const n = data(sub).len;
            return e >= n and std.mem.eql(u8, bytesOf(s)[e - n .. e], data(sub));
        }

        // The chars of s before the sep at offset b, sep and the chars after
        // it
        fn partitionAt(s: *T, sep: *T, b: usize) *Tuple {
            const n = charIndex(s, b);
            const left = partOf(s, 0, b, n);
            const mid = whole(sep);
            const right = partOf(s, b + data(sep).len, data(s).len, length(s) - n - length(sep));
            return tuple3(left, mid, right);
        }

        pub fn partition(s: *T, sep: *T) callconv(.c) *Tuple {
            const b = search(data(s), data(sep)) orelse
                return tuple3(whole(s), empty(T), empty(T));
            return partitionAt(s, sep, b);
        }

        pub fn rpartition(s: *T, sep: *T) callconv(.c) *Tuple {
            const b = rsearch(data(s), data(sep)) orelse
                return tuple3(empty(T), empty(T), whole(s));
            return partitionAt(s, sep, b);
        }

        pub fn replace(s: *T, old: *T, new: *T, maxreplace: ?*Int) callconv(.c) *T {
            const limit = limitOf(maxreplace);
            if (limit == 0)
                return whole(s);
            var pat: Bmh = undefined;
            pat.init(data(old));
            // An empty old occurs before every char and at the end
            const found: i64 = if (old.nbytes == 0) length(s) + 1 else @intCast(pat.count(data(s)));
            const c = @min(limit, found);
            if (c == 0)
                return whole(s);
            // The result can be far longer than the input. The count times
            // the growth of each replacement could overflow, so the count is
            // checked against how many replacements fit instead.
            const growth = new.nbytes - old.nbytes;
            if (growth > 0 and c > @divTrunc(max_str_len - s.nbytes, growth))
                @"$RAISE"(&B_str_too_long_error);
            const nchars = length(s) + c * (length(new) - length(old));
            const res = unfilled(T, nchars, @intCast(s.nbytes + c * growth));
            const src = data(s);
            const out = data(res);
            var p: usize = 0;
            var q: usize = 0;
            for (0..@intCast(c)) |i| {
                // An empty old occurs before every char: step over one char,
                // not one byte
                const n = if (i == 0 or old.nbytes > 0) pat.search(src[p..]).? else charLength(src[p]);
                // Matches often follow each other, and a call of memcpy that
                // copies nothing still costs as much as the rest of the round
                if (n > 0) {
                    @memcpy(out[q..][0..n], src[p..][0..n]);
                    p += n;
                    q += n;
                }
                @memcpy(out[q..][0..data(new).len], data(new));
                p += data(old).len;
                q += data(new).len;
            }
            @memcpy(out[q..], src[p..]);
            return res;
        }

        // The words of s, the runs of chars that are not white space. After
        // maxs words the rest of s, from the start of the next word, is the
        // last one. one_byte is whether each char of s takes one byte.
        fn splitWhitespace(comptime one_byte: bool, s: *T, maxs: i64) *List {
            const p = bytesOf(s);
            const len = data(s).len;
            // Room for the words that ASCII white space separates, which are
            // all the words if each char takes one byte, but no more than
            // maxs words and the rest
            const ascii_words: i64 = @intCast(simd.asciiWords(p, len, kind));
            const res = newList(@intCast(if (ascii_words <= maxs) ascii_words else maxs + 1));
            var words: i64 = 0;
            var i: usize = 0;
            while (true) {
                while (i < len) {
                    const n = if (one_byte) 1 else byteLength(p[i]);
                    if (!isSpace(kind, p + i, n))
                        break;
                    i += n;
                }
                if (i == len)
                    break;
                if (words == maxs) {
                    _ = B_list_base_append(res, part(s, i, len));
                    break;
                }
                const b = i;
                while (i < len) {
                    const n = if (one_byte) 1 else byteLength(p[i]);
                    if (isSpace(kind, p + i, n))
                        break;
                    i += n;
                }
                _ = B_list_base_append(res, part(s, b, i));
                words += 1;
            }
            return res;
        }

        pub fn split(s: *T, sep: ?*T, maxsplit: ?*Int) callconv(.c) *List {
            const maxs = limitOf(maxsplit);
            const sp = sep orelse return if (oneByteChars(s))
                splitWhitespace(true, s, maxs)
            else
                splitWhitespace(false, s, maxs);
            if (sp.nbytes == 0)
                @"$RAISE"(errors.separator);
            // Search for each separator from the end of the previous one and
            // copy every piece once. The first pieces wait on the stack,
            // where the collector sees them, until the list is made: with
            // room for every piece when they are few, or for the count of
            // the rest when there are more.
            const text = data(s);
            const seplen = data(sp).len;
            var pat: Bmh = undefined;
            pat.init(data(sp));
            var first: [32]*T = undefined;
            var n: usize = 0;
            var b: usize = 0;
            while (n < first.len and n < maxs) {
                const k = pat.search(text[b..]) orelse break;
                first[n] = part(s, b, b + k);
                n += 1;
                b += k + seplen;
            }
            var more: usize = 0;
            if (n == first.len and maxs > n)
                more = @min(pat.count(text[b..]), @as(usize, @intCast(maxs)) - n);
            const res = newList(n + more + 1);
            for (first[0..n]) |piece|
                _ = B_list_base_append(res, piece);
            for (0..more) |_| {
                const k = pat.search(text[b..]).?;
                _ = B_list_base_append(res, part(s, b, b + k));
                b += k + seplen;
            }
            _ = B_list_base_append(res, part(s, b, text.len));
            return res;
        }

        pub fn splitlines(s: *T, keepends: ?*Bool) callconv(.c) *List {
            const keep = if (keepends) |k| k.val else false;
            const text = data(s);
            if (text.len == 0)
                return B_listD_new(0);
            // Every \n ends a line, alone or after \r. The list is made with
            // room for as many lines as there are \n, and one more if the
            // last line has none.
            const res = newList(simd.countByte(text.ptr, text.len, '\n') + @intFromBool(text[text.len - 1] != '\n'));
            // The start of the line
            var b: usize = 0;
            while (b < text.len) {
                const i = b + simd.findLineBreak(text.ptr + b, text.len - b, kind);
                if (i == text.len) {
                    _ = B_list_base_append(res, part(s, b, i));
                    break;
                }
                // The line breaks are ASCII, one byte each. \r\n ends a line
                // as one.
                const brk: usize = if (text[i] == '\r' and i + 1 < text.len and text[i + 1] == '\n') 2 else 1;
                _ = B_list_base_append(res, part(s, b, if (keep) i + brk else i));
                b = i + brk;
            }
            return res;
        }

        pub fn join(s: *T, wit: ?*anyopaque, iter: ?*anyopaque) callconv(.c) *T {
            // Joining needs two passes over its parts: one to size the
            // result and one to fill it
            const lst = str_join_parts(wit, iter);
            const n: usize = @intCast(lst.length);
            if (n == 0)
                return empty(T);
            const parts: []const *T = @ptrCast(lst.data.?[0..n]);
            if (n == 1)
                return whole(parts[0]);
            // The total is checked as it grows by a part and a separator, so
            // it can't overflow before it is checked
            var nchars = length(parts[0]);
            var nbytes = parts[0].nbytes;
            for (parts[1..]) |x| {
                nchars += length(s) + length(x);
                nbytes += s.nbytes + x.nbytes;
                if (nbytes > max_str_len)
                    @"$RAISE"(&B_str_too_long_error);
            }
            const res = unfilled(T, nchars, @intCast(nbytes));
            const out = data(res);
            const sep = data(s);
            @memcpy(out[0..data(parts[0]).len], data(parts[0]));
            var q = data(parts[0]).len;
            for (parts[1..]) |x| {
                // Most separators are one byte, which needs no call of memcpy
                if (sep.len == 1) {
                    out[q] = sep[0];
                } else {
                    @memcpy(out[q..][0..sep.len], sep);
                }
                q += sep.len;
                @memcpy(out[q..][0..data(x).len], data(x));
                q += data(x).len;
            }
            return res;
        }

        // The number of bytes of the char that starts with byte c
        inline fn charLength(c: u8) usize {
            return if (T == Str) byteLength(c) else 1;
        }

        inline fn stripSet(cs: ?*T) CharSet {
            return if (cs) |c| CharSet.init(c) else whitespace;
        }

        // The offset in s of the first char from offset b on that is not in
        // set, or e if every char before e is
        inline fn stripStart(s: *const T, b: usize, e: usize, set: *const CharSet) usize {
            var i = b;
            while (i < e) {
                const n = charLength(bytesOf(s)[i]);
                if (!set.has(bytesOf(s) + i, n))
                    break;
                i += n;
            }
            return i;
        }

        // The offset in s after the last char before offset e that is not in
        // set, or b if every char from b on is
        inline fn stripEnd(s: *const T, b: usize, e: usize, set: *const CharSet) usize {
            var i = e;
            while (i > b) {
                // The start of the char before i
                var c = i - 1;
                if (T == Str) {
                    while (bytesOf(s)[c] >> 6 == 2)
                        c -= 1;
                }
                if (!set.has(bytesOf(s) + c, i - c))
                    break;
                i = c;
            }
            return i;
        }

        // The chars of s from offset b to offset e, which are usually near
        // the ends of s, so that the chars outside them are counted
        inline fn stripped(s: *T, b: usize, e: usize) *T {
            return partOf(s, b, e, length(s) - charsBetween(s, 0, b) - charsBetween(s, e, data(s).len));
        }

        pub fn lstrip(s: *T, cs: ?*T) callconv(.c) *T {
            const set = stripSet(cs);
            const len = data(s).len;
            return stripped(s, stripStart(s, 0, len, &set), len);
        }

        pub fn rstrip(s: *T, cs: ?*T) callconv(.c) *T {
            const set = stripSet(cs);
            return stripped(s, 0, stripEnd(s, 0, data(s).len, &set));
        }

        pub fn strip(s: *T, cs: ?*T) callconv(.c) *T {
            const set = stripSet(cs);
            const e = stripEnd(s, 0, data(s).len, &set);
            return stripped(s, stripStart(s, 0, e, &set), e);
        }

        // The fill char of center, ljust and rjust: space, or the one char
        // of fill
        inline fn fillChar(fill: ?*T, err: *Exception) []const u8 {
            const f = fill orelse return " ";
            if (length(f) != 1)
                @"$RAISE"(err);
            return data(f);
        }

        // s with copies of the char f around it, to width chars, left of
        // them before s. width is more than the chars of s.
        fn pad(s: *T, width: i64, f: []const u8, left: i64) *T {
            const n = width - length(s);
            const size: i64 = @intCast(f.len);
            // n is checked on its own first, so n times the bytes of f can't
            // overflow
            if (n > max_str_len or s.nbytes + n * size > max_str_len)
                @"$RAISE"(&B_str_too_long_error);
            const res = unfilled(T, width, @intCast(s.nbytes + n * size));
            const out = data(res);
            const b: usize = @intCast(left * size);
            const e = b + data(s).len;
            fillWith(out[0..b], f);
            @memcpy(out[b..e], data(s));
            fillWith(out[e..], f);
            return res;
        }

        pub fn center(s: *T, width: i64, fill: ?*T) callconv(.c) *T {
            const f = fillChar(fill, errors.center);
            if (width <= length(s))
                return whole(s);
            // An odd fill char more goes after s
            return pad(s, width, f, @divTrunc(width - length(s), 2));
        }

        pub fn ljust(s: *T, width: i64, fill: ?*T) callconv(.c) *T {
            const f = fillChar(fill, errors.ljust);
            if (width <= length(s))
                return whole(s);
            return pad(s, width, f, 0);
        }

        pub fn rjust(s: *T, width: i64, fill: ?*T) callconv(.c) *T {
            const f = fillChar(fill, &B_str_invalid_rjust_fill_error);
            if (width <= length(s))
                return whole(s);
            return pad(s, width, f, width - length(s));
        }

        pub fn zfill(s: *T, width: i64) callconv(.c) *T {
            if (width <= length(s))
                return whole(s);
            const n = width - length(s);
            // n is checked on its own first, so the sum can't overflow
            if (n > max_str_len or s.nbytes + n > max_str_len)
                @"$RAISE"(&B_str_too_long_error);
            const res = unfilled(T, width, @intCast(s.nbytes + n));
            const out = data(res);
            const text = data(s);
            // A sign stays in front of the zeros
            const sign: usize = @intFromBool(text.len > 0 and (text[0] == '+' or text[0] == '-'));
            const zeros: usize = @intCast(n);
            if (sign == 1)
                out[0] = text[0];
            setBytes(out[sign..][0..zeros], '0');
            @memcpy(out[sign + zeros ..], text[sign..]);
            return res;
        }

        const Size = struct { nbytes: usize, nchars: i64 };

        // The size of the tab expansion of s, with a tab stop every tab
        // columns, and when write is true the expansion in out. A tab moves
        // to the next tab stop, and \n and \r to the first column. The
        // chars between them are copied in runs.
        fn expandTabs(comptime write: bool, s: *const T, tab: i64, out: []u8) Size {
            const text = data(s);
            var len: usize = 0;
            var chars: i64 = 0;
            var col: i64 = 0;
            var i: usize = 0;
            while (true) {
                var k = i;
                while (k < text.len) : (k += 1) {
                    const c = bytesOf(s)[k];
                    if (c == '\t' or c == '\n' or c == '\r')
                        break;
                }
                if (k - i > max_str_len - @as(i64, @intCast(len)))
                    @"$RAISE"(&B_str_expandtabs_too_long_error);
                if (write)
                    @memcpy(out[len..][0 .. k - i], text[i..k]);
                const run = charsBetween(s, i, k);
                len += k - i;
                chars += run;
                col += run;
                if (k == text.len)
                    break;
                // A tab or a line break
                const n = if (text[k] == '\t') tab - @rem(col, tab) else 1;
                if (n > max_str_len - @as(i64, @intCast(len)))
                    @"$RAISE"(&B_str_expandtabs_too_long_error);
                if (write)
                    setBytes(out[len..][0..@intCast(n)], if (text[k] == '\t') ' ' else text[k]);
                len += @intCast(n);
                chars += n;
                col = if (text[k] == '\t') col + n else 0;
                i = k + 1;
            }
            return .{ .nbytes = len, .nchars = chars };
        }

        pub fn expandtabs(s: *T, tabsize: ?*Int) callconv(.c) *T {
            // Without tabs s is its own expansion
            _ = findByte(data(s), '\t') orelse return whole(s);
            var tab: i64 = if (tabsize) |t| t.val else 8;
            if (tab <= 0)
                tab = 1;
            const size = expandTabs(false, s, tab, &.{});
            const res = unfilled(T, size.nchars, size.nbytes);
            _ = expandTabs(true, s, tab, data(res));
            return res;
        }

        // s with its first char mapped by first and the others by rest
        inline fn mapped(s: *T, comptime first: CaseMap, comptime rest: CaseMap) *T {
            const p = bytesOf(s);
            const len = data(s).len;
            if (len == 0)
                return whole(s);
            // The chars before offset k map by first
            const k: usize = if (first == rest) 0 else charLength(p[0]);
            if (T == Str and !oneByteChars(s))
                return mapUtf8(s, k, first, rest);
            // The ASCII letters change in blocks, and no other char of one
            // byte does. A str or bytes where none changes is the result.
            const lo = changesFrom(rest);
            const c = if (k == 0) p[0] else mapAscii(first, p[0]);
            if (T != Bytearray and c == p[0] and !simd.hasLetter(p + k, len - k, lo))
                return s;
            const res = unfilled(T, length(s), len);
            bytesOf(res)[0] = c;
            simd.swapLetters(bytesOf(res) + k, p + k, len - k, lo);
            return res;
        }

        pub fn upper(s: *T) callconv(.c) *T {
            return mapped(s, .upper, .upper);
        }

        pub fn lower(s: *T) callconv(.c) *T {
            return mapped(s, .lower, .lower);
        }

        pub fn capitalize(s: *T) callconv(.c) *T {
            return mapped(s, .title, .lower);
        }

        // Whether s has chars and every one of them is in class
        inline fn allInClass(comptime class: CharClass, s: *const T) bool {
            const text = data(s);
            if (text.len == 0)
                return false;
            // In bytes a byte that is not ASCII is in no class
            if (oneByteChars(s))
                return simd.allInClass(bytesOf(s), text.len, class, kind);
            var i: usize = 0;
            while (i < text.len) {
                const n = byteLength(text[i]);
                if (!inClass(class, bytesOf(s) + i, n))
                    return false;
                i += n;
            }
            return true;
        }

        pub fn isalnum(s: *T) callconv(.c) bool {
            return allInClass(.alnum, s);
        }

        pub fn isalpha(s: *T) callconv(.c) bool {
            return allInClass(.alpha, s);
        }

        pub fn isspace(s: *T) callconv(.c) bool {
            return allInClass(.space, s);
        }

        pub fn isascii(s: *T) callconv(.c) bool {
            // A char of a str that is not ASCII takes more than one byte
            return if (T == Str) oneByteChars(s) else simd.isAscii(bytesOf(s), data(s).len);
        }

        pub fn islower(s: *T) callconv(.c) bool {
            // A lower case letter and no upper case or title case one
            const text = data(s);
            if (oneByteChars(s))
                return !simd.hasLetter(bytesOf(s), text.len, 'A') and simd.hasLetter(bytesOf(s), text.len, 'a');
            var cased = false;
            var i: usize = 0;
            while (i < text.len) {
                const n = charLength(text[i]);
                switch (caseOf(bytesOf(s) + i, n)) {
                    .upper => return false,
                    .lower => cased = true,
                    .none => {},
                }
                i += n;
            }
            return cased;
        }

        pub fn isupper(s: *T) callconv(.c) bool {
            // An upper case or title case letter and no lower case one
            const text = data(s);
            if (oneByteChars(s))
                return !simd.hasLetter(bytesOf(s), text.len, 'a') and simd.hasLetter(bytesOf(s), text.len, 'A');
            var cased = false;
            var i: usize = 0;
            while (i < text.len) {
                const n = charLength(text[i]);
                switch (caseOf(bytesOf(s) + i, n)) {
                    .upper => cased = true,
                    .lower => return false,
                    .none => {},
                }
                i += n;
            }
            return cased;
        }

        pub fn istitle(s: *T) callconv(.c) bool {
            // A cased letter, and every run of them starts with its only
            // upper case or title case letter
            const text = data(s);
            var cased = false;
            var in_run = false;
            var i: usize = 0;
            while (i < text.len) {
                const n = charLength(text[i]);
                switch (caseOf(bytesOf(s) + i, n)) {
                    .upper => {
                        if (in_run)
                            return false;
                        cased = true;
                        in_run = true;
                    },
                    .lower => {
                        if (!in_run)
                            return false;
                        cased = true;
                    },
                    .none => in_run = false,
                }
                i += n;
            }
            return cased;
        }
    };
}

// The methods of str that bytes and bytearray do not have
export fn B_strD_isdecimal(s: *Str) callconv(.c) bool {
    return Methods(Str).allInClass(.decimal, s);
}

export fn B_strD_isprintable(s: *Str) callconv(.c) bool {
    return Methods(Str).allInClass(.printable, s);
}

// The methods of bytes and bytearray that str does not have, exported as
// those of Methods are
fn ByteMethods(comptime T: type) type {
    return struct {
        pub fn isdigit(s: *T) callconv(.c) bool {
            return Methods(T).allInClass(.decimal, s);
        }

        pub fn hex(s: *T) callconv(.c) *Str {
            const text = data(s);
            if (text.len == 0)
                return &null_struct;
            if (text.len > max_str_len / 2)
                @"$RAISE"(&B_str_too_long_error);
            const n = 2 * text.len;
            const res = unfilled(Str, @intCast(n), n);
            simd.hexEncode(bytesOf(res), bytesOf(s), text.len);
            return res;
        }

        pub fn from_hex(s: *Str) callconv(.c) *T {
            const text = data(s);
            if (text.len % 2 != 0)
                @"$RAISE"(&B_str_odd_hex_length_error);
            if (text.len == 0)
                return empty(T);
            const n = text.len / 2;
            const res = unfilled(T, @intCast(n), n);
            if (!simd.hexDecode(bytesOf(res), bytesOf(s), n))
                @"$RAISE"(&B_str_invalid_hex_error);
            return res;
        }
    };
}

// The functions that the compiler calls for a slice or a product of a str,
// bytes or bytearray, exported as B_str_getslice, B_bytes_getslice and so on
fn Operators(comptime T: type) type {
    return struct {
        pub fn getslice(s: *T, slc: *Slice) callconv(.c) *T {
            var slen: i64 = undefined;
            var start: i64 = undefined;
            var stop: i64 = undefined;
            var step: i64 = undefined;
            normalize_slice(slc, length(s), &slen, &start, &stop, &step);
            if (slen == 0)
                return empty(T);
            const p = bytesOf(s);
            var t = charOffset(s, start);
            // A contiguous run of chars: of a str or bytes, from view_min
            // bytes up, a view, and else a copy in one go
            if (step == 1) {
                const e = charOffsetAfter(s, t, start, start + slen);
                if (T != Bytearray and e - t >= view_min and e - t < data(s).len)
                    return viewOf(s, t, e, slen);
                return partOf(s, t, e, slen);
            }
            const n: usize = @intCast(slen);
            if (oneByteChars(s)) {
                const res = unfilled(T, slen, n);
                for (data(res), 0..) |*c, j|
                    c.* = p[@intCast(start + @as(i64, @intCast(j)) * step)];
                return res;
            }
            // The first pass computes the length of the result in bytes and
            // the second one copies the chars. Neither steps beyond the last
            // char of the slice.
            var nbytes: usize = 0;
            var u = t;
            for (0..n) |j| {
                nbytes += byteLength(p[u]);
                if (j < n - 1)
                    u = skipChars(s, u, step);
            }
            const res = unfilled(T, slen, nbytes);
            var q: usize = 0;
            for (0..n) |j| {
                const len = byteLength(p[t]);
                @memcpy(bytesOf(res)[q..][0..len], p[t..][0..len]);
                q += len;
                if (j < n - 1)
                    t = skipChars(s, t, step);
            }
            return res;
        }

        pub fn mul(s: *T, n: i64) callconv(.c) *T {
            if (n <= 0 or s.nbytes == 0)
                return empty(T);
            if (n == 1)
                return whole(s);
            // n times the length could overflow, so n is checked against how
            // many copies fit instead
            if (n > @divTrunc(max_str_len, s.nbytes))
                @"$RAISE"(&B_str_too_long_error);
            const text = data(s);
            const nbytes = text.len * @as(usize, @intCast(n));
            const res = unfilled(T, length(s) * n, nbytes);
            const out = data(res);
            if (text.len == 1) {
                setBytes(out, text[0]);
                return res;
            }
            // One copy, then the copies so far copied again, which doubles
            // them until the rest takes fewer
            @memcpy(out[0..text.len], text);
            var done = text.len;
            while (done < nbytes) {
                const k = @min(done, nbytes - done);
                @memcpy(out[done..][0..k], out[0..k]);
                done += k;
            }
            return res;
        }
    };
}

// Exports every pub fn of methods by its name after prefix
fn exportAll(comptime methods: type, comptime prefix: []const u8) void {
    for (@typeInfo(methods).@"struct".decl_names) |name|
        @export(&@field(methods, name), .{ .name = prefix ++ name });
}

comptime {
    exportAll(Methods(Str), "B_strD_");
    exportAll(Methods(Bytes), "B_bytesD_");
    exportAll(Methods(Bytearray), "B_bytearrayD_");
    exportAll(ByteMethods(Bytes), "B_bytesD_");
    exportAll(ByteMethods(Bytearray), "B_bytearrayD_");
    exportAll(Operators(Str), "B_str_");
    exportAll(Operators(Bytes), "B_bytes_");
    exportAll(Operators(Bytearray), "B_bytearray_");
}
