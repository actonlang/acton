// The types str, bytes and bytearray: their structs and methods, their
// iterators and the methods of their witnesses. The vector loops of
// str_simd.zig are inlined into the methods. str_nodes.zig has what makes
// trees of long values, for + and *, and str_format.zig what makes the text
// of values, for repr and the % operator.
//
// str.h is what C sees: the structs, what generated C inlines and the
// declarations of what this file exports. ../c_checks.zig checks them against
// this file.
//
// A raise longjmps out of the Zig frames that called it. Zig knows nothing of
// that, so no defer or errdefer may wait in a function that can raise.

const std = @import("std");
const builtin = @import("builtin");
const simd = @import("str_simd.zig");
const str_format = @import("str_format.zig");
const common = @import("common.zig");
const dict = @import("dict.zig");
const hasher = @import("hasher.zig");
const ilist_tree = @import("ilist_tree.zig");
const int = @import("int.zig");
const none = @import("none.zig");
const registration = @import("registration.zig");
const wbar = @import("../rts/wbar.zig");
const Array = @import("array.zig").Array;
const Bool = @import("bool.zig").Bool;
const Hasher = hasher.Hasher;
const Nodes = @import("str_nodes.zig").Nodes;
const Slice = @import("slice.zig").Slice;

const Word = common.Word;
const Class = common.Class;
const Exception = common.Exception;
const Iterable = common.Iterable;
const Iterator = common.Iterator;
const List = common.List;
const NoneType = common.Opaque("struct B_NoneType");
const Show = common.Show;
const State = common.State;
const Tuple = common.Tuple;
const Int = common.Int;

const str_id = registration.id("STR_ID");
const bytes_id = registration.id("BYTES_ID");
const bytearray_id = registration.id("BYTEARRAY_ID");

pub const c_include =
    \\#include <utf8proc.h>
;

pub const c_values = .{
    .{ "MAX_STR_LEN", max_str_len },
    .{ "ACT_CHUNKS_AHEAD_BYTES", walk_ahead_bytes },
    .{ "UTF8PROC_CATEGORY_LU", utf8proc_category_lu },
    .{ "UTF8PROC_CATEGORY_LL", utf8proc_category_ll },
    .{ "UTF8PROC_CATEGORY_LT", utf8proc_category_lt },
    .{ "UTF8PROC_CATEGORY_LO", utf8proc_category_lo },
    .{ "UTF8PROC_CATEGORY_ND", utf8proc_category_nd },
    .{ "UTF8PROC_CATEGORY_ZS", utf8proc_category_zs },
    .{ "UTF8PROC_BIDI_CLASS_B", utf8proc_bidi_class_b },
    .{ "UTF8PROC_BIDI_CLASS_WS", utf8proc_bidi_class_ws },
    // The kind that the field list of str or bytes gives, as $NEW would
    // allocate a value in, is the class kind, which marks a value by the
    // descriptors of describe whatever its form
    .{ "ACTON_GC_KIND(struct B_str, B_strG_GCFIELDS)", @backingInt(common.Kind.class) },
    .{ "ACTON_GC_KIND(struct B_bytes, B_bytesG_GCFIELDS)", @backingInt(common.Kind.class) },
    .{ "ACTON_GC_KIND(struct B_bytearray, B_bytearrayG_GCFIELDS)", @backingInt(common.kindOf(Bytearray)) },
};

pub const Str = extern struct {
    class: *Class,
    nbytes: i64,
    nchars: i64,
    // nbytes bytes of UTF-8, or null in a node
    bytes: ?[*]const u8,
    // In a header whose bytes lie elsewhere, the block that they lie in, or
    // null for permanent storage. A block's header ends before it.
    base: ?*Str = null,

    pub const c_name = "struct B_str";

    // The methods that bytes and bytearray have too
    const shared = Shared(Str);
    pub const find = shared.find;
    pub const rfind = shared.rfind;
    pub const index = shared.index;
    pub const rindex = shared.rindex;
    pub const count = shared.count;
    pub const startswith = shared.startswith;
    pub const endswith = shared.endswith;
    pub const partition = shared.partition;
    pub const rpartition = shared.rpartition;
    pub const replace = shared.replace;
    pub const split = shared.split;
    pub const splitlines = shared.splitlines;
    pub const join = shared.join;
    pub const lstrip = shared.lstrip;
    pub const rstrip = shared.rstrip;
    pub const strip = shared.strip;
    pub const center = shared.center;
    pub const ljust = shared.ljust;
    pub const rjust = shared.rjust;
    pub const zfill = shared.zfill;
    pub const expandtabs = shared.expandtabs;
    pub const upper = shared.upper;
    pub const lower = shared.lower;
    pub const capitalize = shared.capitalize;
    pub const isalnum = shared.isalnum;
    pub const isalpha = shared.isalpha;
    pub const isspace = shared.isspace;
    pub const isascii = shared.isascii;
    pub const islower = shared.islower;
    pub const isupper = shared.isupper;
    pub const istitle = shared.istitle;

    // The methods that only a str has

    pub fn isdecimal(s: *Str) callconv(.c) bool {
        return shared.allInClass(.decimal, s);
    }

    pub fn isprintable(s: *Str) callconv(.c) bool {
        return shared.allInClass(.printable, s);
    }

    pub fn encode(s: *Str) callconv(.c) *Bytes {
        const res = unfilled(Bytes, 0, sizeOf(s));
        copyAll(s, bytesOf(res));
        return res;
    }

    // The constructor and serialization

    fn new(wit: *Show, x: Word) callconv(.c) *Str {
        return owned(textOf(wit, x));
    }

    pub fn __init__(self: *Str, wit: *Show, x: Word) callconv(.c) ?*NoneType {
        const res = flat(textOf(wit, x));
        self.nchars = res.nchars;
        self.nbytes = res.nbytes;
        self.bytes = res.bytes;
        self.base = blockOf(res);
        return null;
    }

    // str(x) by the witness of x, which is not called for None
    fn textOf(wit: *Show, x: Word) *Str {
        return if (x == null) none.str else wit.str(x);
    }

    // The row holds the two lengths and then the bytes, with a 0 byte after
    // them: $add_header zeroes the row
    pub fn __serialize__(s: *Str, state: *State) callconv(.c) void {
        const row = c.@"$add_header"(str_id, 3 + @divTrunc(s.nbytes, @sizeOf(Word)), state);
        row.blob()[0] = @ptrFromInt(sizeOf(s));
        row.blob()[1] = @ptrFromInt(@as(usize, @intCast(s.nchars)));
        copyAll(s, @ptrCast(row.blob() + 2));
    }

    pub fn __deserialize__(_: ?*Str, state: *State) callconv(.c) *Str {
        const row = state.takeRow();
        const res = unfilled(Str, @intCast(@intFromPtr(row.blob()[1])), @intFromPtr(row.blob()[0]));
        @memcpy(data(res), @as([*]const u8, @ptrCast(row.blob() + 2)));
        return res;
    }

    // What C and generated code make strs of

    // The shared str of no bytes or of one ASCII char
    inline fn sharedOf(text: []const u8) ?*Str {
        if (text.len == 0)
            return empty(Str);
        if (text.len == 1 and text[0] < 0x80)
            return asciiChar(text[0]);
        return null;
    }

    // The number of chars in text, or a ValueError if it is not valid UTF-8
    fn charsIn(text: []const u8) i64 {
        const n = simd.utf8Chars(text.ptr, text.len) orelse raiseValueError("Unicode decode error");
        return @intCast(n);
    }

    // A str over text, which is permanent storage that is never freed or
    // changed
    pub fn borrow(text: []const u8) *Str {
        if (sharedOf(text)) |s|
            return s;
        const nchars = charsIn(text);
        const res = borrowed(Str, text);
        res.nchars = nchars;
        return res;
    }

    // A str of a copy of text
    pub fn copy(text: []const u8) *Str {
        if (sharedOf(text)) |s|
            return s;
        const nchars = charsIn(text);
        const res = unfilled(Str, nchars, text.len);
        @memcpy(bytesOf(res), text);
        return res;
    }

    // s, new and with room for n bytes or more, as the str of the UTF-8 that
    // lies in its first n bytes, or the shared str of that text
    pub fn filled(s: *Str, n: usize) *Str {
        const text = bytesOf(s)[0..n];
        if (sharedOf(text)) |x|
            return x;
        s.nchars = charsIn(text);
        s.nbytes = @intCast(n);
        return s;
    }

    // filled for n bytes that a function like printf wrote, or a ValueError
    // for the negative number that it returns for an invalid format
    fn printed(s: *Str, n: c_int) callconv(.c) *Str {
        if (n < 0)
            str_format.raiseInvalid();
        return s.filled(@intCast(n));
    }

    // A copy of s that ends with a NUL. A NUL in s raises nul_error, or gives
    // null when that is null.
    fn toCString(s: *Str, nul_error: ?*common.Opaque("struct B_ValueError")) callconv(.c) ?[*:0]const u8 {
        const res = common.pointerFree(u8, sizeOf(s) + 1);
        if (!copyNoNul(s, res.ptr))
            common.c.@"$RAISE"(@ptrCast(@alignCast(nul_error orelse return null)));
        res[sizeOf(s)] = 0;
        return @ptrCast(res.ptr);
    }

    // Copies the bytes of s to out and returns true, or returns false at the
    // first leaf that holds a NUL. Out of line, for its walk: see Walk.
    noinline fn copyNoNul(s: *Str, out: [*]u8) bool {
        var w: Walk(Str, true) = undefined;
        w.begin(s);
        var n: usize = 0;
        while (w.next()) |leaf| {
            if (findByte(data(leaf), 0) != null)
                return false;
            @memcpy(out[n..][0..data(leaf).len], data(leaf));
            n += data(leaf).len;
        }
        return true;
    }

    // left, the strs of elems with ", " between them, and right: the text of
    // a collection
    fn bracketed(left: c_char, elems: *List, right: c_char) callconv(.c) *Str {
        const parts: []const *Str = @ptrCast(elems.elements());
        // The total is checked as it grows, so it can't overflow before it is
        // checked
        var nbytes: i64 = 2;
        var nchars: i64 = 2;
        for (parts, 0..) |x, i| {
            const sep: i64 = if (i > 0) 2 else 0;
            nbytes += sep + x.nbytes;
            nchars += sep + x.nchars;
            checkLen(nbytes);
        }
        const res = unfilled(Str, nchars, @intCast(nbytes));
        const out = data(res);
        out[0] = @bitCast(left);
        var n: usize = 1;
        for (parts, 0..) |x, i| {
            if (i > 0) {
                out[n..][0..2].* = ", ".*;
                n += 2;
            }
            copyAll(x, out.ptr + n);
            n += sizeOf(x);
        }
        out[n] = @bitCast(right);
        return res;
    }

    // The offset in s, which is flat, of char i
    fn byteNo(s: *Str, i: i64) callconv(.c) i64 {
        return @intCast(skipChars(s, 0, i));
    }

    // The number of the char at offset b in s, which is flat
    fn charNo(s: *Str, b: i64) callconv(.c) i64 {
        return charsBetween(s, 0, @intCast(b));
    }

    // What generated code calls for a str without a witness

    const @"bool" = shared.bool;
    const compare = shared.compare;
    const eql = shared.eql;
    const lt = shared.lt;
    const hash = shared.hash;
    const getslice = shared.getslice;
    const mul = shared.mul;
    const add = Nodes(Str).add;
    const concat = Nodes(Str).concat;
    const repr = str_format.repr;

    // What std.fmt prints for {f}
    pub fn format(s: *Str, w: *std.Io.Writer) std.Io.Writer.Error!void {
        return w.writeAll(common.strData(s));
    }

    fn str(s: *Str) callconv(.c) *Str {
        return s;
    }

    // str(s) of a str
    fn fromStr(s: *Str) callconv(.c) *Str {
        return owned(s);
    }

    fn zero() callconv(.c) *Str {
        return empty(Str);
    }

    fn iter(s: *Str) callconv(.c) *Iterator {
        return @ptrCast(IteratorD_str.new(s));
    }

    fn fromiter(wit: ?*Iterable, iterable: Word) callconv(.c) *Str {
        return empty(Str).join(wit, iterable);
    }

    // Whether s, a node, holds the bytes at text, as many as s has
    fn eqlText(s: *Str, text: [*]const c_char, _: i64) callconv(.c) bool {
        var w: Walk(Str, true) = undefined;
        w.begin(s);
        var n: usize = 0;
        while (w.next()) |leaf| {
            if (!eqlBytes(data(leaf), @ptrCast(text[n..][0..data(leaf).len])))
                return false;
            n += data(leaf).len;
        }
        return true;
    }

    const index_message = common.staticStr("index outside str");

    fn getitem(s: *Str, i: i64) callconv(.c) *Str {
        // A negative index counts from the end
        const ix = if (i < 0) i + s.nchars else i;
        if (ix < 0 or ix >= s.nchars)
            c.B_IndexError_raise(i, @constCast(&index_message));
        if (isNode(s)) {
            const leaf, _, const first = leafOfChar(s, ix);
            return charAt(leaf, charOffset(leaf, ix - first));
        }
        return charAt(s, charOffset(s, ix));
    }

    fn contains(s: *Str, sub: *Str) callconv(.c) bool {
        if (isNode(s) or isNode(sub)) {
            if (!isNode(s) or isNode(sub) or sub.nbytes > copy_limit)
                return search(data(flat(s)), data(flat(sub))) != null;
            if (sub.nbytes == 0)
                return true;
            if (sub.nbytes > s.nbytes)
                return false;
            var pat: Bmh = undefined;
            pat.init(data(sub));
            var first = First{};
            scan(s, 0, sizeOf(s), &pat, &first);
            return first.at != null;
        }
        return search(data(s), data(sub)) != null;
    }
};

pub const Bytes = extern struct {
    class: *Class,
    nbytes: i64,
    // as in a Str
    bytes: ?[*]const u8,
    base: ?*Bytes = null,

    pub const c_name = "struct B_bytes";

    // The methods that str has too
    const shared = Shared(Bytes);
    pub const find = shared.find;
    pub const rfind = shared.rfind;
    pub const index = shared.index;
    pub const rindex = shared.rindex;
    pub const count = shared.count;
    pub const startswith = shared.startswith;
    pub const endswith = shared.endswith;
    pub const partition = shared.partition;
    pub const rpartition = shared.rpartition;
    pub const replace = shared.replace;
    pub const split = shared.split;
    pub const splitlines = shared.splitlines;
    pub const join = shared.join;
    pub const lstrip = shared.lstrip;
    pub const rstrip = shared.rstrip;
    pub const strip = shared.strip;
    pub const center = shared.center;
    pub const ljust = shared.ljust;
    pub const rjust = shared.rjust;
    pub const zfill = shared.zfill;
    pub const expandtabs = shared.expandtabs;
    pub const upper = shared.upper;
    pub const lower = shared.lower;
    pub const capitalize = shared.capitalize;
    pub const isalnum = shared.isalnum;
    pub const isalpha = shared.isalpha;
    pub const isspace = shared.isspace;
    pub const isascii = shared.isascii;
    pub const islower = shared.islower;
    pub const isupper = shared.isupper;
    pub const istitle = shared.istitle;

    // The methods that a str does not have
    const byte = ByteMethods(Bytes);
    pub const isdigit = byte.isdigit;
    pub const hex = byte.hex;
    pub const from_hex = byte.from_hex;

    // A node is copied leaf by leaf and the copy validated, as a leaf of a
    // bytes can end inside a char
    pub fn decode(b: *Bytes) callconv(.c) *Str {
        if (!isNode(b))
            return Str.copy(data(b));
        const res = unfilled(Str, 0, sizeOf(b));
        copyAll(b, bytesOf(res));
        return res.filled(sizeOf(b));
    }

    // The constructor and serialization

    // bytes(x) of a bytes x is x or a copy, as owned makes it, and of any
    // other iterable a new bytes of its values
    fn new(wit: ?*Iterable, iterable: Word) callconv(.c) *Bytes {
        if (iterable) |x| {
            const b: *Bytes = @ptrCast(@alignCast(x));
            if (b.class == &c.B_bytesG_methods)
                return owned(b);
        }
        return fromValues(wit, iterable);
    }

    // A new bytes of the values of iterable
    fn fromValues(wit: ?*Iterable, iterable: Word) *Bytes {
        const values = Values.of(wit, iterable, block_header);
        const res: *Bytes = @ptrCast(@alignCast(values.memory));
        res.class = &c.B_bytesG_methods;
        res.nbytes = @intCast(values.len);
        res.bytes = values.items();
        return res;
    }

    pub fn __init__(self: *Bytes, wit: ?*Iterable, iterable: Word) callconv(.c) ?*NoneType {
        const res = fromValues(wit, iterable);
        self.nbytes = res.nbytes;
        self.bytes = res.bytes;
        self.base = res;
        return null;
    }

    pub fn __serialize__(b: *Bytes, state: *State) callconv(.c) void {
        const row = c.@"$add_header"(bytes_id, 1 + wordsFor(b.nbytes), state);
        row.blob()[0] = @ptrFromInt(sizeOf(b));
        copyAll(b, @ptrCast(row.blob() + 1));
    }

    pub fn __deserialize__(_: ?*Bytes, state: *State) callconv(.c) *Bytes {
        const row = state.takeRow();
        const res = unfilled(Bytes, 0, @intFromPtr(row.blob()[0]));
        @memcpy(data(res), @as([*]const u8, @ptrCast(row.blob() + 1)));
        return res;
    }

    // A bytes over text, which is permanent storage, as Str.borrow
    pub fn borrow(text: []const u8) *Bytes {
        return borrowed(Bytes, text);
    }

    // A bytes of a copy of text
    pub fn copy(text: []const u8) *Bytes {
        const res = unfilled(Bytes, 0, text.len);
        @memcpy(bytesOf(res), text);
        return res;
    }

    // What generated code calls for a bytes without a witness

    const @"bool" = shared.bool;
    const eql = shared.eql;
    const lt = shared.lt;
    const hash = shared.hash;
    const getslice = shared.getslice;
    const mul = shared.mul;
    const add = Nodes(Bytes).add;
    const concat = Nodes(Bytes).concat;
    const repr = str;

    fn zero() callconv(.c) *Bytes {
        return empty(Bytes);
    }

    fn iter(b: *Bytes) callconv(.c) *Iterator {
        return @ptrCast(IteratorD_bytes.new(b));
    }

    fn str(b: *Bytes) callconv(.c) *Str {
        return str_format.quoted("b", data(flat(b)), "");
    }

    const index_message = common.staticStr("getitem: index outside bytes");

    fn getitem(b: *Bytes, i: i64) callconv(.c) i64 {
        const ix = position(b.nbytes, i, &index_message);
        const leaf, const first = leafOfByte(b, ix);
        return bytesOf(leaf)[ix - first];
    }

    fn contains(b: *Bytes, n: i64) callconv(.c) bool {
        if (n < 0 or n > 255)
            return false;
        var w: Walk(Bytes, true) = undefined;
        w.begin(b);
        while (w.next()) |leaf| {
            if (findByte(data(leaf), @intCast(n)) != null)
                return true;
        }
        return false;
    }
};

// A node: it holds two strs, its children, in place of bytes
const StrN = extern struct {
    class: *Class,
    nbytes: i64,
    nchars: i64,
    bytes: ?[*]u8,
    left: *Str,
    right: *Str,
    depth: i64,

    pub const c_name = "struct B_strN";
};

const BytesN = extern struct {
    class: *Class,
    nbytes: i64,
    bytes: ?[*]u8,
    left: *Bytes,
    right: *Bytes,
    depth: i64,

    pub const c_name = "struct B_bytesN";
};

// Stores the descriptors of str and bytes, by which the collector marks the
// views and nodes, of the class kind: the word of a view's base and a node's
// left, and the word of a node's right, which a view, allocated one word
// longer than its struct, holds as zero. Not bytes, which in a view points
// into the block that base holds and in a node is null. Blocks and borrowed
// headers are of the pointer-free kind, which the collector does not scan.
// The extension initialization of __builtin__ calls it before the module
// initialization describes the classes, which leaves a descriptor that a
// class has as it is.
fn describe() callconv(.c) void {
    c.B_strG_methods.descriptor = comptime childrenOf(Str);
    c.B_bytesG_methods.descriptor = comptime childrenOf(Bytes);
}

// The bitmap descriptor of the children of a node of T
fn childrenOf(comptime T: type) usize {
    const N = Node(T);
    std.debug.assert(@offsetOf(N, "bytes") == @offsetOf(T, "bytes"));
    std.debug.assert(@offsetOf(N, "left") == @offsetOf(T, "base"));
    std.debug.assert(@offsetOf(N, "right") == @sizeOf(T));
    const children = extern struct {
        class: *Class,
        rest: [@offsetOf(N, "left") / @sizeOf(usize) - 1]usize,
        left: *T,
        right: *T,
    };
    return common.descriptor(children);
}

pub const Bytearray = extern struct {
    class: *Class,
    str: [*]u8,
    nbytes: i64,
    capacity: i64,

    pub const c_name = "struct B_bytearray";

    // The methods that str has too
    const shared = Shared(Bytearray);
    pub const find = shared.find;
    pub const rfind = shared.rfind;
    pub const index = shared.index;
    pub const rindex = shared.rindex;
    pub const count = shared.count;
    pub const startswith = shared.startswith;
    pub const endswith = shared.endswith;
    pub const partition = shared.partition;
    pub const rpartition = shared.rpartition;
    pub const replace = shared.replace;
    pub const split = shared.split;
    pub const splitlines = shared.splitlines;
    pub const join = shared.join;
    pub const lstrip = shared.lstrip;
    pub const rstrip = shared.rstrip;
    pub const strip = shared.strip;
    pub const center = shared.center;
    pub const ljust = shared.ljust;
    pub const rjust = shared.rjust;
    pub const zfill = shared.zfill;
    pub const expandtabs = shared.expandtabs;
    pub const upper = shared.upper;
    pub const lower = shared.lower;
    pub const capitalize = shared.capitalize;
    pub const isalnum = shared.isalnum;
    pub const isalpha = shared.isalpha;
    pub const isspace = shared.isspace;
    pub const isascii = shared.isascii;
    pub const islower = shared.islower;
    pub const isupper = shared.isupper;
    pub const istitle = shared.istitle;

    // The methods that a str does not have
    const byte = ByteMethods(Bytearray);
    pub const isdigit = byte.isdigit;
    pub const hex = byte.hex;
    pub const from_hex = byte.from_hex;

    pub fn decode(b: *Bytearray) callconv(.c) *Str {
        return Str.copy(data(b));
    }

    // The constructor and serialization

    fn new(b: *Bytes) callconv(.c) *Bytearray {
        const res = unfilled(Bytearray, 0, sizeOf(b));
        copyAll(b, res.str);
        return res;
    }

    pub fn __init__(self: *Bytearray, b: *Bytes) callconv(.c) ?*NoneType {
        self.nbytes = b.nbytes;
        self.capacity = b.nbytes;
        self.str = common.pointerFree(u8, sizeOf(b)).ptr;
        copyAll(b, self.str);
        return null;
    }

    pub fn __serialize__(b: *Bytearray, state: *State) callconv(.c) void {
        const row = c.@"$add_header"(bytearray_id, 1 + wordsFor(b.nbytes), state);
        row.blob()[0] = @ptrFromInt(sizeOf(b));
        copyAll(b, @ptrCast(row.blob() + 1));
    }

    pub fn __deserialize__(restored: ?*Bytearray, state: *State) callconv(.c) *Bytearray {
        const row = state.takeRow();
        const res = restored orelse common.cleared(Bytearray, common.kindOf(Bytearray), &c.B_bytearrayG_methods);
        res.class = &c.B_bytearrayG_methods;
        const text = common.pointerFree(u8, @intFromPtr(row.blob()[0]));
        @memcpy(text, @as([*]const u8, @ptrCast(row.blob() + 1)));
        // The --db restore fills a bytearray that an earlier pass allocated
        wbar.store(&res.str, text.ptr);
        res.nbytes = @intCast(text.len);
        res.capacity = @intCast(text.len);
        return res;
    }

    // What generated code calls for a bytearray without a witness

    const @"bool" = shared.bool;
    const eql = shared.eql;
    const lt = shared.lt;
    const getslice = shared.getslice;
    const mul = shared.mul;
    const repr = toStr;

    fn toStr(b: *Bytearray) callconv(.c) *Str {
        return str_format.quoted("bytearray(b", data(b), ")");
    }

    fn zero() callconv(.c) *Bytearray {
        return empty(Bytearray);
    }

    fn fromiter(wit: ?*Iterable, iterable: Word) callconv(.c) *Bytearray {
        const values = Values.of(wit, iterable, 0);
        return common.new(Bytearray{
            .class = &c.B_bytearrayG_methods,
            .str = values.memory.?,
            .nbytes = @intCast(values.len),
            .capacity = @intCast(values.capacity),
        });
    }

    fn iter(b: *Bytearray) callconv(.c) *Iterator {
        return @ptrCast(IteratorD_bytearray.new(b));
    }

    // The iterator owns a copy, so a later change of b does not show in it
    fn reversed(b: *Bytearray) callconv(.c) *Iterator {
        const res = whole(b);
        std.mem.reverse(u8, data(res));
        return res.iter();
    }

    fn reverse(b: *Bytearray) callconv(.c) ?*NoneType {
        std.mem.reverse(u8, data(b));
        return null;
    }

    fn contains(b: *Bytearray, n: i64) callconv(.c) bool {
        return n >= 0 and n <= 255 and findByte(data(b), @intCast(n)) != null;
    }

    // Memory for n more bytes
    inline fn reserve(b: *Bytearray, n: usize) void {
        const total = b.nbytes + @as(i64, @intCast(n));
        if (b.capacity < total)
            b.grow(total);
    }

    // Doubles the capacity until n bytes fit
    noinline fn grow(b: *Bytearray, n: i64) void {
        checkLen(n);
        var capacity = @max(b.capacity, 1);
        while (capacity < n) capacity <<= 1;
        // Doubling can pass the limit on lengths
        capacity = @min(capacity, max_str_len);
        wbar.store(&b.str, resized(b.str, @intCast(capacity)));
        b.capacity = capacity;
    }

    const getitem_message = common.staticStr("getitem: index outside bytearray");
    const setitem_message = common.staticStr("setitem: index outside bytearray");
    const delitem_message = common.staticStr("delitem: index outside bytearray");

    fn getitem(b: *Bytearray, i: i64) callconv(.c) i64 {
        return b.str[position(b.nbytes, i, &getitem_message)];
    }

    fn setitem(b: *Bytearray, i: i64, val: i64) callconv(.c) ?*NoneType {
        const ix = position(b.nbytes, i, &setitem_message);
        b.str[ix] = byteOf(val, "setitem for bytearray: value outside [0..255]");
        return null;
    }

    fn delitem(b: *Bytearray, i: i64) callconv(.c) ?*NoneType {
        const ix = position(b.nbytes, i, &delitem_message);
        b.move(ix + 1, ix);
        b.nbytes -= 1;
        return null;
    }

    // Moves the bytes from offset from on to offset to
    fn move(b: *Bytearray, from: usize, to: usize) void {
        const n = sizeOf(b) - from;
        @memmove(b.str[to..][0..n], b.str[from..][0..n]);
    }

    fn insert(b: *Bytearray, i: i64, val: i64) callconv(.c) ?*NoneType {
        const x = byteOf(val, "insert for bytearray: value outside [0..255]");
        const ix: usize = @intCast(if (i < 0) @max(b.nbytes + i, 0) else @min(i, b.nbytes));
        b.reserve(1);
        b.move(ix, ix + 1);
        b.str[ix] = x;
        b.nbytes += 1;
        return null;
    }

    fn append(b: *Bytearray, val: i64) callconv(.c) ?*NoneType {
        const x = byteOf(val, "append for bytearray: value outside [0..255]");
        b.reserve(1);
        b.str[sizeOf(b)] = x;
        b.nbytes += 1;
        return null;
    }

    fn setslice(b: *Bytearray, wit: *Iterable, slc: *Slice, iterable: Word) callconv(.c) ?*NoneType {
        const new_bytes = empty(Bytearray);
        const it = wit.iter(iterable);
        while (it.next()) |x| _ = new_bytes.append(int.value(i64, x.?));
        const text = data(new_bytes);
        const part = slc.of(b.nbytes);
        const old_len: usize = @intCast(part.len);
        if (part.step != 1) {
            if (text.len != old_len)
                raiseValueError("setslice for bytearray: illegal slice");
            for (text, 0..) |x, i| b.str[part.at(i)] = x;
            return null;
        }
        const from = part.at(0);
        if (text.len > old_len)
            b.reserve(text.len - old_len);
        if (text.len != old_len) {
            b.move(from + old_len, from + text.len);
            b.nbytes += new_bytes.nbytes - part.len;
        }
        @memcpy(b.str[from..][0..text.len], text);
        return null;
    }

    fn delslice(b: *Bytearray, slc: *Slice) callconv(.c) ?*NoneType {
        const part = slc.of(b.nbytes);
        if (part.len == 0)
            return null;
        const deleted: usize = @intCast(part.len);
        // With a backward step the last byte of the slice is the first in b
        const from = part.at(if (part.step < 0) deleted - 1 else 0);
        const gap = @abs(part.step) - 1;
        // The bytes between two deleted ones move down as one block
        const text = data(b)[from..];
        for (0..deleted - 1) |i|
            @memmove(text[i * gap ..][0..gap], text[i * (gap + 1) + 1 ..][0..gap]);
        const last = (deleted - 1) * (gap + 1) + 1;
        const rest = text.len - last;
        @memmove(text[last - deleted ..][0..rest], text[last..][0..rest]);
        b.nbytes -= part.len;
        return null;
    }

    fn add(a: *Bytearray, b: *Bytearray) callconv(.c) *Bytearray {
        checkLen(a.nbytes + b.nbytes);
        const res = unfilled(Bytearray, 0, sizeOf(a) + sizeOf(b));
        @memcpy(res.str, data(a));
        @memcpy(res.str + sizeOf(a), data(b));
        return res;
    }

    fn iadd(a: *Bytearray, b: *Bytearray) callconv(.c) *Bytearray {
        // b can be a, whose bytes reserve moves
        const n = sizeOf(b);
        a.reserve(n);
        @memcpy(a.str[sizeOf(a)..][0..n], b.str[0..n]);
        a.nbytes += @intCast(n);
        return a;
    }

    // Repeats the bytes of b n times in b, or removes them if n <= 0. Only
    // the added copies are written.
    fn imul(b: *Bytearray, n: i64) callconv(.c) *Bytearray {
        if (n <= 0) {
            b.nbytes = 0;
            return b;
        }
        if (b.nbytes == 0 or n == 1)
            return b;
        const len = sizeOf(b);
        const nbytes = repeatedLen(b, n);
        b.reserve(nbytes - len);
        repeat(b.str[0..nbytes], len);
        b.nbytes = @intCast(nbytes);
        return b;
    }
};

const Utf8procProperty = extern struct {
    category: i16,
    combining_class: i16,
    bidi_class: i16,

    pub const c_start = "utf8proc_property_t";
};

// MAX_STR_LEN in str.h: the longest str, bytes or bytearray, in bytes
pub const max_str_len: i64 = std.math.maxInt(i64) / 8;

// What this file uses of C
pub const c = struct {
    // The classes of the objects that the methods make
    pub extern var B_strG_methods: Class;
    pub extern var B_bytesG_methods: Class;
    pub extern var B_bytearrayG_methods: Class;
    pub extern var B_arrayG_methods: Class;
    pub extern var B_CollectionG_methods: Class;
    pub extern var B_IteratorG_methods: Class;
    pub extern var B_ValueErrorG_methods: Class;

    pub extern var B_ShowD_strG_witness: *Show;
    pub extern var B_ShowD_bytesG_witness: *Show;
    pub extern var B_ShowD_bytearrayG_witness: *Show;
    pub extern var B_CollectionD_SequenceD_listG_witness: *Iterable;
    pub extern var B_CollectionD_ISequenceD_ilistG_witness: *Iterable;

    pub extern fn B_IndexError_raise(index: i64, message: ?*Str) noreturn;
    pub extern fn B_KeyError_raise(show_key: *Show, key: Word, message: ?*Str) noreturn;
    pub extern fn @"$add_header"(class_id: c_int, blob_size: i64, state: *State) *common.Row;
    pub extern fn acton_realloc_atomic(ptr: ?*anyopaque, size: usize) ?*anyopaque;

    pub extern fn malloc(size: usize) ?*anyopaque;
    pub extern fn memcmp(a: *const anyopaque, b: *const anyopaque, n: usize) c_int;

    pub extern fn utf8proc_get_property(cp: i32) *const Utf8procProperty;
    pub extern fn utf8proc_toupper(cp: i32) i32;
    pub extern fn utf8proc_tolower(cp: i32) i32;
    pub extern fn utf8proc_totitle(cp: i32) i32;
};

// Raises a ValueError with message
pub fn raiseValueError(comptime message: []const u8) noreturn {
    common.raise(&c.B_ValueErrorG_methods, message);
}

pub fn raiseTooLong() noreturn {
    raiseValueError("result too long");
}

// The length of a result is computed in 64 bits and checked with this before
// allocating it. The terms added up are lengths, which are at most
// max_str_len, and counts and widths checked on their own first, multiplied
// by at most 4, so the sum can't overflow. A count times a length can, and is
// checked by division instead.
pub inline fn checkLen(nbytes: i64) void {
    if (nbytes > max_str_len)
        raiseTooLong();
}

// The position of index i among n elements, where a negative index counts
// from the end, or an IndexError with message
inline fn position(n: i64, i: i64, message: *const Str) usize {
    const ix = if (i < 0) n + i else i;
    if (ix < 0 or ix >= n)
        c.B_IndexError_raise(ix, @constCast(message));
    return @intCast(ix);
}

// n as a byte, or a ValueError with message
inline fn byteOf(n: i64, comptime message: []const u8) u8 {
    if (n < 0 or n > 255)
        raiseValueError(message);
    return @intCast(n);
}

// The number of words that hold n bytes
fn wordsFor(n: i64) i64 {
    return @divTrunc(n + @sizeOf(Word) - 1, @sizeOf(Word));
}

// Whether a and b, of the same length, hold the same bytes
inline fn eqlBytes(a: []const u8, b: []const u8) bool {
    return c.memcmp(a.ptr, b.ptr, a.len) == 0;
}

// The class of T, a str, bytes or bytearray
pub inline fn classOf(comptime T: type) *Class {
    return switch (T) {
        Str => &c.B_strG_methods,
        Bytes => &c.B_bytesG_methods,
        Bytearray => &c.B_bytearrayG_methods,
        else => comptime unreachable,
    };
}

// The bytes of s, a str, bytes or bytearray, which is flat: a node's bytes
// field is null
pub inline fn bytesOf(s: anytype) [*]u8 {
    return if (@TypeOf(s.*) == Bytearray) s.str else @constCast(s.bytes.?);
}

// The bytes of s, a str, bytes or bytearray, as a slice
pub inline fn data(s: anytype) []u8 {
    return bytesOf(s)[0..@intCast(s.nbytes)];
}

// Whether each char of s takes one byte: in a str if it is ASCII, and always
// in a bytes or bytearray, where every byte counts as a char
inline fn oneByteChars(s: anytype) bool {
    return @TypeOf(s.*) != Str or s.nchars == s.nbytes;
}

// The number of chars in s
pub inline fn length(s: anytype) i64 {
    return if (@TypeOf(s.*) == Str) s.nchars else s.nbytes;
}

// A str or bytes that is made here is one block: a header of block_header
// bytes with its data right behind it, and no base field. The pointers in the
// header lead to the class, which is static, and into the block itself, so
// the block is pointer-free. The header of a bytes, 24 bytes, is padded to
// the size of that of a str, so that the data of both start at the same
// offset.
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
// hold nchars chars. Its base is s's block, so views never chain. It is one
// word longer than T, so that the word under a node's right, which the
// descriptor of its class names, is its own and zero.
inline fn viewOf(s: anytype, b: usize, e: usize, nchars: i64) @TypeOf(s) {
    const T = @TypeOf(s.*);
    const res: *T = @ptrCast(@alignCast(common.make(.class, classOf(T), @sizeOf(T) + @sizeOf(usize))));
    if (T == Str)
        res.nchars = nchars;
    res.nbytes = @intCast(e - b);
    res.bytes = bytesOf(s) + b;
    res.base = blockOf(s);
    return res;
}

// A header of T, a str or bytes, over text, which is permanent storage: it
// holds nothing that the collector follows
fn borrowed(comptime T: type, text: []const u8) *T {
    const res: *T = @ptrCast(@alignCast(common.make(.pointer_free, classOf(T), @sizeOf(T))));
    res.nbytes = @intCast(text.len);
    res.bytes = text.ptr;
    res.base = null;
    return res;
}

// A new T of nchars chars in nbytes bytes, which the caller fills in: a str
// or bytes as one block, a bytearray as a header and its data, which can
// grow. The data is nbytes long, with nothing after it. NUL is an ordinary
// byte.
pub inline fn unfilled(comptime T: type, nchars: i64, nbytes: usize) *T {
    switch (T) {
        Str, Bytes => {
            const block = common.make(.pointer_free, classOf(T), block_header + nbytes);
            const res: *T = @ptrCast(@alignCast(block));
            if (T == Str) {
                std.debug.assert(nbytes >= nchars);
                res.nchars = nchars;
            }
            res.nbytes = @intCast(nbytes);
            res.bytes = @as([*]u8, @ptrCast(block)) + block_header;
            return res;
        },
        Bytearray => {
            const res = common.cleared(T, comptime common.kindOf(T), classOf(T));
            res.capacity = @intCast(nbytes);
            res.nbytes = @intCast(nbytes);
            res.str = common.pointerFree(u8, nbytes).ptr;
            return res;
        },
        else => comptime unreachable,
    }
}

// The memory at p, pointer-free data or null for none, resized to n bytes
fn resized(p: ?[*]u8, n: usize) [*]u8 {
    return @ptrCast(c.acton_realloc_atomic(p, n) orelse common.raiseNoMemory());
}

// Fills out with copies of its first n bytes, twice as many each time
pub fn repeat(out: []u8, n: usize) void {
    var done = n;
    while (done < out.len) {
        const more = @min(done, out.len - done);
        @memcpy(out[done..][0..more], out[0..more]);
        done += more;
    }
}

// The number of bytes in n copies of s, n > 0, which is not empty. n times
// the length could overflow, so n is checked against how many copies fit.
fn repeatedLen(s: anytype, n: i64) usize {
    if (n > @divTrunc(max_str_len, s.nbytes))
        raiseTooLong();
    return @intCast(s.nbytes * n);
}

// The shared values: the empty str and bytes, and the str of each ASCII char

const empty_str = common.staticStr("");
const empty_bytes: Bytes = .{ .class = &c.B_bytesG_methods, .nbytes = 0, .bytes = "" };

const ascii_chars: [128]Str = blk: {
    var strs: [128]Str = undefined;
    for (&strs, 0..) |*s, ch|
        s.* = common.staticStr(&[_]u8{ch});
    break :blk strs;
};

inline fn asciiChar(ch: u8) *Str {
    return @constCast(&ascii_chars[ch]);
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

// A new tuple of x, y and z, as $NEWTUPLE in tuple.h makes it
inline fn tuple3(x: *anyopaque, y: *anyopaque, z: *anyopaque) *Tuple {
    const bytes = @sizeOf(Tuple) + 3 * @sizeOf(Word);
    const t: *Tuple = @ptrCast(@alignCast(common.make(.normal, &common.c.B_tupleG_methods, bytes)));
    t.size = 3;
    t.components()[0..3].* = .{ x, y, z };
    return t;
}

// The empty str or bytes, or a new empty bytearray, which can grow
pub inline fn empty(comptime T: type) *T {
    return switch (T) {
        Str => @constCast(&empty_str),
        Bytes => @constCast(&empty_bytes),
        Bytearray => unfilled(Bytearray, 0, 0),
        else => comptime unreachable,
    };
}

// A new empty list with room for n items
inline fn newList(n: u64) *List {
    return List.sized(@intCast(@min(n, List.max_len)));
}

// The number of bytes of the char that starts with byte ch
inline fn byteLength(ch: u8) usize {
    if (ch < 0x80)
        return 1;
    if (ch < 0xe0)
        return 2;
    if (ch < 0xf0)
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

// The str of the char at p, in valid UTF-8
pub inline fn charFrom(p: [*]const u8) *Str {
    if (p[0] < 0x80)
        return asciiChar(p[0]);
    return longChar(p, byteLength(p[0]));
}

// The str of the char with code point n, or null if there is none. Surrogates
// are not chars and have no UTF-8 encoding.
pub fn fromCodePoint(n: i64) ?*Str {
    var char: [4]u8 = undefined;
    _ = std.unicode.utf8Encode(std.math.cast(u21, n) orelse return null, &char) catch return null;
    return charFrom(&char);
}

// A new str of the char at p, of n bytes, 2 to 4
inline fn longChar(p: [*]const u8, n: usize) *Str {
    const res = unfilled(Str, 1, n);
    // Copies of a size known here need no call of memcpy
    switch (n) {
        inline 2, 3, 4 => |size| bytesOf(res)[0..size].* = p[0..size].*,
        else => unreachable,
    }
    return res;
}

// The str of the char at offset b in s
inline fn charAt(s: *const Str, b: usize) *Str {
    return charFrom(bytesOf(s) + b);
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

// s, a str or bytes, itself when it is a block or its bytes lie in permanent
// storage, and else, for a node or a view of a block, a copy into a block of
// its own, which keeps no other value's bytes alive
fn owned(s: anytype) @TypeOf(s) {
    if (isNode(s))
        return flatten(s);
    const block = blockOf(s);
    return if (block == null or block == s) s else copyPart(s, 0, data(s).len, length(s));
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

// The nchars chars of s from offset b to offset e, neither all of s nor
// none: of a str or bytes a view from view_min bytes up, and else a copy
inline fn viewOrCopy(s: anytype, b: usize, e: usize, nchars: i64) @TypeOf(s) {
    if (@TypeOf(s.*) != Bytearray and e - b >= view_min)
        return viewOf(s, b, e, nchars);
    return copyPart(s, b, e, nchars);
}

// The nchars chars of s, which is flat, from offset b to offset e, both
// offsets of chars in s or its length, as a slice: s itself or the empty
// value, a view or a copy
inline fn sliceOf(s: anytype, b: usize, e: usize, nchars: i64) @TypeOf(s) {
    return allOrNothing(s, b, e) orelse viewOrCopy(s, b, e, nchars);
}

// sliceOf, for chars that are counted
inline fn slicePart(s: anytype, b: usize, e: usize) @TypeOf(s) {
    return allOrNothing(s, b, e) orelse viewOrCopy(s, b, e, charsBetween(s, b, e));
}

// The bits that a continuation byte adds to a code point
inline fn contBits(ch: u8) i32 {
    return ch & 0x3f;
}

// The code point of the char of n bytes at p, in valid UTF-8
pub inline fn decode(p: [*]const u8, n: usize) i32 {
    const ch: i32 = p[0];
    return switch (n) {
        1 => ch,
        2 => ((ch & 0x1f) << 6) | contBits(p[1]),
        3 => ((ch & 0x0f) << 12) | (contBits(p[1]) << 6) | contBits(p[2]),
        else => ((ch & 0x07) << 18) | (contBits(p[1]) << 12) | (contBits(p[2]) << 6) | contBits(p[3]),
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
    const prop = c.utf8proc_get_property(decode(p, n));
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

// Not in c, since string.h makes it a macro on some systems, which the checks
// of c can't declare again
extern fn memchr(p: *const anyopaque, ch: c_int, n: usize) ?*anyopaque;

// The offset in text of the first byte ch
pub inline fn findByte(text: []const u8, ch: u8) ?usize {
    const found = memchr(text.ptr, ch, text.len) orelse return null;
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
        for (pat[0 .. pat.len - 1], 0..) |ch, i|
            self.skip[ch] = @min(pat.len - 1 - i, max_skip);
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

// A pattern prepared for searches from the end of a text, which a search
// for the last occurrence in each of many texts builds once. The window
// moves from the end of text towards its start. The byte where it starts
// decides how far: to the first byte of pat after pat[0] that equals it, or
// past it if none does.
const Rbmh = struct {
    skip: [256]u16 align(16),
    pat: []const u8,

    inline fn init(self: *Rbmh, pat: []const u8) void {
        self.pat = pat;
        const m = pat.len;
        if (m < 2)
            return;
        self.skip = @splat(@min(m, max_skip));
        var i = m - 1;
        while (i > 0) : (i -= 1)
            self.skip[pat[i]] = @min(i, max_skip);
    }

    // The offset in text of the last occurrence of the pattern
    fn search(self: *const Rbmh, text: []const u8) ?usize {
        const pat = self.pat;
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
        var k = text.len - m;
        while (true) {
            if (text[k] == pat[0] and std.mem.eql(u8, text[k + 1 ..][0 .. m - 1], pat[1..]))
                return k;
            const d = self.skip[text[k]];
            if (d > k)
                return null;
            k -= d;
        }
    }
};

// The offset in text of the last occurrence of pat
fn rsearch(text: []const u8, pat: []const u8) ?usize {
    var r: Rbmh = undefined;
    r.init(pat);
    return r.search(text);
}

// The number of times that replace and split work at most. A negative number,
// like none, sets no limit.
inline fn limitOf(n: ?*Int) i64 {
    const limit = if (n) |k| k.val else -1;
    return if (limit < 0) std.math.maxInt(i64) else limit;
}

// Nodes //////////////////////////////////////////////////////////////////////

// A value of at most this many bytes is flat, and a slice of a node of at
// most this many bytes is one flat copy
pub const copy_limit = 1024;

// The entries of a walk stack, more than any node is deep
const walk_depth = 96;

// Whether s, a str, bytes or bytearray, is a node. A bytearray never is.
pub inline fn isNode(s: anytype) bool {
    return @TypeOf(s.*) != Bytearray and s.bytes == null;
}

// The node struct of T, a str or bytes
pub fn Node(comptime T: type) type {
    return if (T == Str) StrN else BytesN;
}

// s, a node, as its node struct
pub inline fn nodeOf(s: anytype) *Node(@TypeOf(s.*)) {
    return @ptrCast(@alignCast(s));
}

// The number of bytes of s, a str, bytes or bytearray, a node too
pub inline fn sizeOf(s: anytype) usize {
    return @intCast(s.nbytes);
}

// A new flat value of the bytes of s, a str or bytes
noinline fn flatten(s: anytype) @TypeOf(s) {
    const res = unfilled(@TypeOf(s.*), length(s), sizeOf(s));
    copyAll(s, bytesOf(res));
    return res;
}

// s itself when it is flat, else a new flat value of its bytes, which the
// methods that build new bytes read in place of a node
pub inline fn flat(s: anytype) @TypeOf(s) {
    return if (isNode(s)) flatten(s) else s;
}

// A walk of a value of walk_ahead_bytes or more finds leaves up to walk_find
// ahead of the one it hands out, each prefetched, and prefetches the bytes of
// the leaf walk_load ahead, whose header has loaded by then, into the second
// level cache: in a tree larger than the caches, the walk would otherwise
// wait on memory for the header and the bytes of every leaf. It finds one
// leaf ahead at its first step and twice as many at each step after, up to
// walk_find, so that a walk that stops early, as a comparison of values that
// differ in their first leaf does, reads no more than it hands out.
//
// A walk of a smaller value, whose leaves are likely in the caches, hands out
// one leaf at a time with no prefetch. A walk where the leaf walk_load ahead
// has been the one before it walk_same times in a row, as in a value repeated
// with *, stops finding leaves ahead, which there cost more than they gain,
// and goes on one leaf at a time once it has handed out those it found.
//
// These numbers were measured on an Apple M4 Pro only, and another processor
// may want others. walk_ahead_bytes follows the size of the caches.
// walk_load_bytes follows how many misses the processor keeps in flight and
// how far its own prefetcher runs ahead: a leaf of 2048 bytes takes 17
// prefetches with lines of 128 bytes, and 33 with lines of 64. walk_find and
// walk_load follow how long memory takes against the work at each leaf, and
// the hint into the second level cache what the processor does with it
// (PREFETCHT1 on x86_64). The trees of test/perf/src/string_ropes.act,
// balanced from 4 to 128 MiB and random, show what each gains, and the trees
// of one shared leaf in string_operations.act, at 8 KiB and 1 GiB, what a
// walk costs where the work at each leaf is least.
const walk_ahead_bytes = 8 << 20;
const walk_find = 8;
const walk_load = 4;
const walk_same = 8;
// The bytes of a leaf prefetched, at most: all of a leaf that + copies
// together from two of at most copy_limit bytes
const walk_load_bytes = 2 * copy_limit;
// The leaves found, which a node of depth 1 can take one past walk_find
const walk_ahead = 16;
// The bytes that a prefetch loads, a cache line: 128 on Apple's arm64
// processors and 64 on most others
const cache_line = if (builtin.cpu.arch == .aarch64 and builtin.os.tag.isDarwin()) 128 else 64;

comptime {
    std.debug.assert(std.math.isPowerOfTwo(walk_find));
    std.debug.assert(walk_find + 1 <= walk_ahead);
    std.debug.assert(std.math.isPowerOfTwo(walk_ahead));
}

// A walk over the leaves of a node of T, a str or bytes: forward from the
// leaf that holds a given byte, or back from it. The collector scans the
// stack, so a pointer that an earlier call left in an entry of a walk that
// is not written yet keeps alive what it points to, such as an earlier
// result. A function that holds a walk is out of line where its callers
// allocate, so that the walk is on the stack only while it runs, and one
// that allocates while it holds a walk clears it first.
pub fn Walk(comptime T: type, comptime forward: bool) type {
    return extern struct {
        const Self = @This();

        // The subtrees still to walk, the next one on top: the first sp
        // entries, or in a walk that finds leaves ahead the first asp, with
        // sp 0. next and following take the next leaf from the first sp
        // entries, and where there are none, in a walk that finds leaves
        // ahead, call nextAhead and followingAhead, out of line: so they
        // are as small as a walk that finds no leaves ahead needs, and
        // inline where they are called.
        stack: [walk_depth]*T,
        sp: usize,
        asp: usize,
        // The leaves found and not handed out, in order from head, and the
        // number to find ahead, which doubles at each step up to walk_find
        // so that a walk that stops early reads no more than it hands out,
        // or 0 in a walk that hands out one leaf at a time
        ahead: [walk_ahead]*T,
        head: usize,
        count: usize,
        want: usize,
        // The leaf whose bytes were prefetched last, and the times in a row
        // that it came again
        loaded: ?*T,
        same: usize,

        fn reset(self: *Self) void {
            self.sp = 0;
            self.asp = 0;
            self.head = 0;
            self.count = 0;
            self.want = 0;
            self.loaded = null;
            self.same = 0;
        }

        // Before the first leaf of s, which next returns, in a walk forward,
        // or after the last one in a walk back. An empty s has no leaf.
        pub fn begin(self: *Self, s: *T) void {
            self.reset();
            if (s.nbytes == 0)
                return;
            self.stack[0] = s;
            if (sizeOf(s) >= walk_ahead_bytes) {
                self.asp = 1;
                self.want = 1;
            } else {
                self.sp = 1;
            }
        }

        // The leaf of s that holds byte b, b < s.nbytes, and the offset of
        // its first byte in s. The subtrees after it are left on the stack,
        // or those before it in a walk back. A walk is declared undefined,
        // and start sets each field that it reads before it writes it.
        // Clearing the stack and the leaves found costs about a kilobyte of
        // stores, so only a walk that is on the stack during an allocation
        // is cleared, by clear.
        fn start(self: *Self, s: *T, b: usize) struct { *T, usize } {
            self.reset();
            var x = s;
            var off: usize = 0;
            while (isNode(x)) {
                const n = nodeOf(x);
                const ln = sizeOf(n.left);
                if (b - off < ln) {
                    if (forward)
                        self.push(n.right);
                    x = n.left;
                } else {
                    if (!forward)
                        self.push(n.left);
                    off += ln;
                    x = n.right;
                }
            }
            if (sizeOf(s) >= walk_ahead_bytes) {
                self.asp = self.sp;
                self.sp = 0;
                self.want = 1;
            }
            return .{ x, off };
        }

        // Zeroes the subtrees still to walk and the leaves found
        fn clear(self: *Self) void {
            @memset(std.mem.asBytes(&self.stack), 0);
            @memset(std.mem.asBytes(&self.ahead), 0);
        }

        // The next leaf of the walk, or null after the last
        pub fn next(self: *Self) ?*T {
            if (self.sp == 0)
                return if (self.want > 0) self.nextAhead() else null;
            return self.step();
        }

        // The first leaf of the subtree on top of the first sp entries,
        // sp > 0, whose later children go on the stack on the way down
        inline fn step(self: *Self) *T {
            self.sp -= 1;
            var x = self.stack[self.sp];
            while (isNode(x)) {
                const n = nodeOf(x);
                if (forward) {
                    self.push(n.right);
                    x = n.left;
                } else {
                    self.push(n.left);
                    x = n.right;
                }
            }
            return x;
        }

        // The next leaf where the first sp entries are none: of a walk that
        // finds leaves ahead, or after the last. A walk that has stopped
        // finding leaves ahead and has handed out those it found moves the
        // subtrees still to walk to the first sp entries.
        noinline fn nextAhead(self: *Self) ?*T {
            if (self.same < walk_same) {
                self.find();
                if (self.want < walk_find)
                    self.want *= 2;
                if (self.count > walk_load) {
                    const y = self.ahead[(self.head + walk_load) % walk_ahead];
                    if (y != self.loaded) {
                        self.loaded = y;
                        self.same = 0;
                        load(y);
                    } else {
                        self.same += 1;
                    }
                }
            }
            if (self.count > 0) {
                const x = self.ahead[self.head];
                self.head = (self.head + 1) % walk_ahead;
                self.count -= 1;
                return x;
            }
            self.handOver();
            return if (self.sp > 0) self.step() else null;
        }

        // Moves the subtrees still to walk to the first sp entries, for the
        // walk to go on one leaf at a time
        inline fn handOver(self: *Self) void {
            self.sp = self.asp;
            self.asp = 0;
            self.want = 0;
        }

        // The leaf that next returns, or null after the last, which the
        // walk does not move to
        fn following(self: *Self) ?*T {
            if (self.sp == 0)
                return if (self.want > 0) self.followingAhead() else null;
            return self.followingStep();
        }

        // The first leaf of the subtree on top of the first sp entries,
        // sp > 0
        inline fn followingStep(self: *const Self) *T {
            var x = self.stack[self.sp - 1];
            while (isNode(x)) {
                const n = nodeOf(x);
                x = if (forward) n.left else n.right;
            }
            return x;
        }

        // following where the first sp entries are none, as nextAhead
        noinline fn followingAhead(self: *Self) ?*T {
            if (self.same < walk_same)
                self.find();
            if (self.count > 0)
                return self.ahead[self.head];
            self.handOver();
            return if (self.sp > 0) self.followingStep() else null;
        }

        // The first byte of the leaf that next returns
        fn peek(self: *Self) ?u8 {
            const x = self.following() orelse return null;
            return bytesOf(x)[0];
        }

        // Finds leaves until want of them wait or the walk ends: the first
        // leaf of the subtree on top of the first asp entries, whose later
        // children go on the stack on the way down. Both children of a node
        // of depth 1 are leaves, found without reading them.
        fn find(self: *Self) void {
            while (self.count < self.want and self.asp > 0) {
                self.asp -= 1;
                var x = self.stack[self.asp];
                while (isNode(x)) {
                    const n = nodeOf(x);
                    const first = if (forward) n.left else n.right;
                    const later = if (forward) n.right else n.left;
                    @prefetch(later, .{});
                    if (n.depth == 1) {
                        @prefetch(first, .{});
                        self.found(first);
                        x = later;
                        break;
                    }
                    self.stack[self.asp] = later;
                    self.asp += 1;
                    x = first;
                }
                self.found(x);
            }
        }

        inline fn found(self: *Self, x: *T) void {
            self.ahead[(self.head + self.count) % walk_ahead] = x;
            self.count += 1;
        }

        // Prefetches into the second level cache each line that holds
        // some of the bytes of leaf y read first, walk_load_bytes at most:
        // one step of a line from the first of them, and the line of the
        // last, which the steps miss when the first does not start a line
        fn load(y: *T) void {
            const d = data(y);
            const m = @min(d.len, walk_load_bytes);
            const from = d.ptr + (if (forward) 0 else d.len - m);
            var o: usize = 0;
            while (o < m) : (o += cache_line)
                @prefetch(from + o, .{ .locality = 2 });
            @prefetch(from + m - 1, .{ .locality = 2 });
        }

        inline fn push(self: *Self, x: *T) void {
            self.stack[self.sp] = x;
            self.sp += 1;
        }
    };
}

// Adds the bytes of s, a str or bytes, to h. The leaves of a node, one after
// the other, give the hash of the flat value.
pub fn addToHash(s: anytype, h: *std.hash.Wyhash) void {
    if (!isNode(s))
        return h.update(data(s));
    var w: Walk(@TypeOf(s.*), true) = undefined;
    w.begin(s);
    while (w.next()) |leaf| h.update(data(leaf));
}

// The order of the bytes of a and b, two strs or bytes, compared run by run
// where their leaves overlap, as memcmp orders them, a shorter value first
// when it is a prefix of the other
noinline fn orderLeaves(a: anytype, b: @TypeOf(a)) c_int {
    const T = @TypeOf(a.*);
    var wa: Walk(T, true) = undefined;
    var wb: Walk(T, true) = undefined;
    wa.begin(a);
    wb.begin(b);
    // What is left of the leaf of each: nothing after its last leaf, as no
    // leaf is empty
    var x: []const u8 = &.{};
    var y: []const u8 = &.{};
    while (true) {
        if (x.len == 0)
            x = if (wa.next()) |leaf| data(leaf) else x;
        if (y.len == 0)
            y = if (wb.next()) |leaf| data(leaf) else y;
        if (x.len == 0 or y.len == 0)
            return @as(c_int, @intFromBool(x.len > 0)) - @intFromBool(y.len > 0);
        const n = @min(x.len, y.len);
        const order = c.memcmp(x.ptr, y.ptr, n);
        if (order != 0)
            return order;
        x = x[n..];
        y = y[n..];
    }
}

// The leaf of s, a node, that holds char i, 0 <= i <= length(s), the last
// leaf for i = length(s), with the offsets in s of its first byte and its
// first char: a descent by the lengths of the children in chars
fn leafOfChar(s: anytype, i: i64) struct { @TypeOf(s), usize, i64 } {
    var x = s;
    var b: usize = 0;
    var first: i64 = 0;
    while (isNode(x)) {
        const n = nodeOf(x);
        if (i - first < length(n.left)) {
            x = n.left;
        } else {
            first += length(n.left);
            b += sizeOf(n.left);
            x = n.right;
        }
    }
    return .{ x, b, first };
}

// The offset in s, a node, of char i, 0 <= i <= length(s)
fn nodeCharOffset(s: anytype, i: i64) usize {
    if (oneByteChars(s))
        return @intCast(i);
    const leaf, const b, const first = leafOfChar(s, i);
    return b + charOffset(leaf, i - first);
}

// The offset in s, a str or a node, of char i, 0 <= i <= length(s)
pub fn offsetOf(s: *Str, i: i64) usize {
    return if (isNode(s)) nodeCharOffset(s, i) else charOffset(s, i);
}

// The number of chars in s, a node, before offset b, the offset of a char in
// s or its length
fn nodeCharIndex(s: anytype, b: usize) i64 {
    if (oneByteChars(s))
        return @intCast(b);
    var x = s;
    var off: usize = 0;
    var chars: i64 = 0;
    while (isNode(x)) {
        const n = nodeOf(x);
        const ln = sizeOf(n.left);
        if (b - off < ln) {
            x = n.left;
        } else {
            off += ln;
            chars += length(n.left);
            x = n.right;
        }
    }
    return chars + charIndex(x, b - off);
}

// The leaf of s, a node, that holds byte b, b < sizeOf(s), with the offset
// in s of its first byte: a descent by the sizes of the children
fn leafOfByte(s: anytype, b: usize) struct { @TypeOf(s), usize } {
    var x = s;
    var off: usize = 0;
    while (isNode(x)) {
        const n = nodeOf(x);
        const ln = sizeOf(n.left);
        if (b - off < ln) {
            x = n.left;
        } else {
            off += ln;
            x = n.right;
        }
    }
    return .{ x, off };
}

// Copies the bytes of s, a node, from offset b to offset e, b < e, to out.
// Out of line, for its walk: see Walk.
noinline fn copyRange(s: anytype, b: usize, e: usize, out: [*]u8) void {
    var w: Walk(@TypeOf(s.*), true) = undefined;
    const first = w.start(s, b);
    var leaf = first[0];
    var lb = b - first[1];
    var q: usize = 0;
    while (true) {
        const k = @min(data(leaf).len - lb, e - b - q);
        @memcpy(out[q..][0..k], bytesOf(leaf)[lb..][0..k]);
        q += k;
        if (q == e - b)
            return;
        leaf = w.next().?;
        lb = 0;
    }
}

// Copies the bytes of s, a str, bytes or bytearray, a node too, to out
inline fn copyAll(s: anytype, out: [*]u8) void {
    if (isNode(s)) {
        copyRange(s, 0, sizeOf(s), out);
    } else {
        @memcpy(out[0..data(s).len], data(s));
    }
}

// Copies the first n bytes of s, a node too, to out
pub fn copyStart(s: *Str, n: usize, out: [*]u8) void {
    if (n == 0)
        return;
    if (isNode(s)) {
        copyRange(s, 0, n, out);
    } else {
        @memcpy(out[0..n], data(s)[0..n]);
    }
}

// The chars of x from offset b to offset e, both offsets of chars in x or
// its length, b < e: x itself when they are all of it, a slice of a leaf, or
// the pieces of its two children joined by cat. The new nodes are no deeper
// than x.
fn sliceTree(x: anytype, b: usize, e: usize) @TypeOf(x) {
    if (b == 0 and e == sizeOf(x))
        return x;
    if (!isNode(x))
        return viewOrCopy(x, b, e, charsBetween(x, b, e));
    const n = nodeOf(x);
    const ln = sizeOf(n.left);
    if (e <= ln)
        return sliceTree(n.left, b, e);
    if (b >= ln)
        return sliceTree(n.right, b - ln, e - ln);
    return Nodes(@TypeOf(x.*)).cat(sliceTree(n.left, b, ln), sliceTree(n.right, 0, e - ln));
}

// The chars of s, a node, from offset b to offset e, both offsets of chars
// in s or its length, as a slice: s itself when they are all of it, a slice
// of one leaf as sliceOf makes it when they lie in that leaf, one flat copy
// when they hold at most the copy limit, and else a new node over the
// subtrees of s that they cover, with the leaves at its edges sliced.
// nchars, if the caller knows it, is the number of chars they hold.
fn nodeSlice(s: anytype, b: usize, e: usize, nchars: ?i64) @TypeOf(s) {
    const T = @TypeOf(s.*);
    if (b == e)
        return empty(T);
    if (b == 0 and e == sizeOf(s))
        return s;
    const leaf, const off = leafOfByte(s, b);
    if (e - off <= data(leaf).len)
        return sliceOf(leaf, b - off, e - off, nchars orelse charsBetween(leaf, b - off, e - off));
    if (e - b > copy_limit)
        return sliceTree(s, b, e);
    const res = unfilled(T, 0, e - b);
    copyRange(s, b, e, bytesOf(res));
    if (T == Str)
        res.nchars = nchars orelse @intCast(simd.charStarts(bytesOf(res), e - b));
    return res;
}

// Whether the bytes of s from offset b on begin with the bytes of sub, of
// which s holds at least as many from b on, s and sub each flat or a node:
// the leaves of both read in place, side by side
fn eqlValueAt(s: anytype, b: usize, sub: @TypeOf(s)) bool {
    if (sub.nbytes == 0)
        return true;
    const T = @TypeOf(s.*);
    var ws: Walk(T, true) = undefined;
    var wp: Walk(T, true) = undefined;
    const first = ws.start(s, b);
    const first_sub = wp.start(sub, 0);
    var a = data(first[0])[b - first[1] ..];
    var p = data(first_sub[0]);
    while (true) {
        const k = @min(a.len, p.len);
        if (!std.mem.eql(u8, a[0..k], p[0..k]))
            return false;
        a = a[k..];
        p = p[k..];
        if (p.len == 0)
            p = data(wp.next() orelse return true);
        if (a.len == 0)
            a = data(ws.next().?);
    }
}

// The bytes that a search over the leaves of a node gathers: the leaves
// shorter than the pattern, and the bytes on either side of a leaf
// boundary
const gather_size = 4 * copy_limit;

// The matches of the pattern of pat in the bytes of s, a node, from offset
// b to offset e, that do not overlap, from the first on: ctx.found(offset)
// for each, which returns whether to go on. A ctx whose found allocates
// declares allocates, and scan then clears its walk and its buffer first.
// Out of line, for its walk: see Walk. pat holds 1 to copy_limit bytes,
// m. The leaves are read as one stream: a leaf of m bytes or more is
// searched in place, and the m - 1 bytes before it, gathered over as many
// leaves as it takes, are searched together with its first m - 1 bytes.
// The leaves shorter than m are gathered with them. A match resumes the
// search after its end.
noinline fn scan(s: anytype, b: usize, e: usize, pat: *const Bmh, ctx: anytype) void {
    const m = pat.pat.len;
    const keep = m - 1;
    var w: Walk(@TypeOf(s.*), true) = undefined;
    // The gathered bytes, which start at offset gb in s
    var buf: [gather_size]u8 = undefined;
    if (@hasDecl(@TypeOf(ctx.*), "allocates")) {
        w.clear();
        @memset(&buf, 0);
    }
    const first = w.start(s, b);
    var leaf = first[0];
    var lb = b - first[1];
    var n: usize = 0;
    var gb = b;
    // Where the next match can start
    var from = b;
    var pos = b;
    while (true) {
        const part = bytesOf(leaf)[lb..][0..@min(data(leaf).len - lb, e - pos)];
        const k = if (part.len < m) part.len else keep;
        if (n + k > buf.len) {
            if (!searchIn(buf[0..n], gb, pat, &from, ctx))
                return;
            std.mem.copyForwards(u8, buf[0..keep], buf[n - keep .. n]);
            gb += n - keep;
            n = keep;
        }
        @memcpy(buf[n..][0..k], part[0..k]);
        n += k;
        if (part.len >= m) {
            if (n > k and !searchIn(buf[0..n], gb, pat, &from, ctx))
                return;
            if (!searchIn(part, pos, pat, &from, ctx))
                return;
            @memcpy(buf[0..keep], part[part.len - keep ..]);
            n = keep;
            gb = pos + part.len - keep;
        }
        pos += part.len;
        if (pos == e)
            break;
        leaf = w.next().?;
        lb = 0;
    }
    if (n >= m)
        _ = searchIn(buf[0..n], gb, pat, &from, ctx);
}

// The matches of pat in text, which starts at offset t in the value
// searched, from offset from.* on, that do not overlap: ctx.found(offset) for
// each, which returns whether to go on, and from.* after its end. Whether
// the search goes on.
fn searchIn(text: []const u8, t: usize, pat: *const Bmh, from: *usize, ctx: anytype) bool {
    const m = pat.pat.len;
    var i = if (from.* > t) from.* - t else 0;
    while (i + m <= text.len) {
        const k = pat.search(text[i..]) orelse return true;
        from.* = t + i + k + m;
        if (!ctx.found(t + i + k))
            return false;
        i += k + m;
    }
    return true;
}

// The offset in s, a node, of the last match of the pattern of pat in the
// bytes from offset b to offset e: scan from the end, the gathered bytes
// held at the end of the buffer. Out of line, for its walk: see Walk.
noinline fn lastMatch(s: anytype, b: usize, e: usize, pat: *const Rbmh) ?usize {
    const m = pat.pat.len;
    const keep = m - 1;
    var w: Walk(@TypeOf(s.*), false) = undefined;
    const first = w.start(s, e - 1);
    var leaf = first[0];
    var lstart = first[1];
    // The gathered bytes, which end at offset ge in s
    var buf: [gather_size]u8 = undefined;
    var n: usize = 0;
    var ge = e;
    var pos = e;
    while (true) {
        const ps = @max(lstart, b);
        const part = bytesOf(leaf)[ps - lstart .. pos - lstart];
        const k = if (part.len < m) part.len else keep;
        if (n + k > buf.len) {
            if (pat.search(buf[buf.len - n ..])) |i|
                return ge - n + i;
            std.mem.copyBackwards(u8, buf[buf.len - keep ..], buf[buf.len - n ..][0..keep]);
            ge = ge - n + keep;
            n = keep;
        }
        @memcpy(buf[buf.len - n - k ..][0..k], part[part.len - k ..]);
        n += k;
        if (part.len >= m) {
            if (n > k) {
                if (pat.search(buf[buf.len - n ..])) |i|
                    return ge - n + i;
            }
            if (pat.search(part)) |i|
                return ps + i;
            @memcpy(buf[buf.len - keep ..], part[0..keep]);
            n = keep;
            ge = ps + keep;
        }
        pos = ps;
        if (pos == b)
            break;
        leaf = w.next().?;
        lstart = pos - data(leaf).len;
    }
    if (n >= m) {
        if (pat.search(buf[buf.len - n ..])) |i|
            return ge - n + i;
    }
    return null;
}

// The contexts of scan: the first match, and the number of matches
const First = struct {
    at: ?usize = null,

    fn found(self: *First, p: usize) bool {
        self.at = p;
        return false;
    }
};

const Counter = struct {
    n: usize = 0,

    fn found(self: *Counter, _: usize) bool {
        self.n += 1;
        return true;
    }
};

// The chars that strip, lstrip and rstrip remove: the ones of one byte in a
// set of bits, and the others, which only a str has, by comparison with the
// chars of the str that gives them
const CharSet = struct {
    bits: [2]u128,
    // The chars of the str, when some of them take more than one byte
    others: []const u8,

    fn init(cs: anytype) CharSet {
        var set = CharSet{ .bits = .{ 0, 0 }, .others = &.{} };
        for (data(cs)) |ch|
            set.bits[ch >> 7] |= @as(u128, 1) << @intCast(ch & 0x7f);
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
    for (" \t\n\r\x0b\x0c") |ch|
        set.bits[0] |= @as(u128, 1) << ch;
    break :blk set;
};

// setBytes for more than 16 bytes, with stores of 16 bytes, the last one
// overlapping the one before. A call of memset costs more for the short runs
// of pads, but less for runs of more than 256 bytes. The loop stays out of
// the callers.
noinline fn setLong(out: []u8, ch: u8) void {
    if (out.len > 256) {
        @memset(out, ch);
        return;
    }
    const w: @Vector(16, u8) = @splat(ch);
    const p = out.ptr;
    var i: usize = 0;
    while (out.len - i > 16) : (i += 16)
        @as(*align(1) @Vector(16, u8), @ptrCast(p + i)).* = w;
    @as(*align(1) @Vector(16, u8), @ptrCast(p + out.len - 16)).* = w;
}

// Sets the bytes of out to ch
inline fn setBytes(out: []u8, ch: u8) void {
    const n = out.len;
    if (n > 16)
        return setLong(out, ch);
    // Two stores that overlap set from one to two times their size. Each
    // byte of v is ch, so the byte order does not matter.
    const v = @as(u64, ch) * 0x0101010101010101;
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
        p[0] = ch;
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
        .upper => c.utf8proc_toupper(cp),
        .lower => c.utf8proc_tolower(cp),
        .title => c.utf8proc_totitle(cp),
    };
}

// The first ASCII letter that m changes: 'a' for upper and title case, 'A'
// for lower case. m changes the 26 letters from it and no other ASCII char.
inline fn changesFrom(comptime m: CaseMap) u8 {
    return if (m == .lower) 'A' else 'a';
}

inline fn mapAscii(comptime m: CaseMap, ch: u8) u8 {
    return if (simd.isLetterFrom(ch, changesFrom(m))) ch ^ 0x20 else ch;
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
    const ch: u32 = @intCast(cp);
    if (ch < 0x80) {
        out[0] = @intCast(ch);
        return 1;
    }
    if (ch < 0x800) {
        out[0] = @intCast(0xc0 | (ch >> 6));
        out[1] = @intCast(0x80 | (ch & 0x3f));
        return 2;
    }
    if (ch < 0x10000) {
        out[0] = @intCast(0xe0 | (ch >> 12));
        out[1] = @intCast(0x80 | ((ch >> 6) & 0x3f));
        out[2] = @intCast(0x80 | (ch & 0x3f));
        return 3;
    }
    out[0] = @intCast(0xf0 | (ch >> 18));
    out[1] = @intCast(0x80 | ((ch >> 12) & 0x3f));
    out[2] = @intCast(0x80 | ((ch >> 6) & 0x3f));
    out[3] = @intCast(0x80 | (ch & 0x3f));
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
        const ch = p[i];
        if (ch < 0x80) {
            const d = mapAscii(m, ch);
            if (write) {
                out[o] = d;
            } else {
                changed = changed or d != ch;
            }
            i += 1;
            o += 1;
            continue;
        }
        const n = byteLength(ch);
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
    checkLen(@intCast(nbytes));
    const res = unfilled(Str, s.nchars, nbytes);
    const o = if (k > 0) encode(d, bytesOf(res)) else 0;
    _ = mapRest(true, rest, s, k, bytesOf(res) + o);
    return res;
}

// The category of the char of n bytes at p, which is not ASCII
inline fn category(p: [*]const u8, n: usize) i16 {
    return c.utf8proc_get_property(decode(p, n)).category;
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
// compiled for each of the types T, which names each of them as its own
fn Shared(comptime T: type) type {
    return struct {
        const kind: simd.Kind = if (T == Str) .str else .bytes;

        // Whether a value of T can be a node: a bytearray never is
        const nodes = T != Bytearray;

        // The messages of the errors that name the type
        const errors = switch (T) {
            Str => .{
                .separator = "split: separator is empty string",
                .center = "center: fill string not single char",
                .ljust = "ljust: fill str not single char",
                .rindex = "rindex: substring not found",
            },
            Bytes => .{
                .separator = "split for bytes: separator is empty string",
                .center = "center: fill bytes not single char",
                .ljust = "bytes ljust: fill array not single char",
                .rindex = "rindex for bytes: substring not found",
            },
            Bytearray => .{
                .separator = "split for bytearray: separator is empty string",
                .center = "center: fill bytearray not single char",
                .ljust = "bytearray ljust: fill array not single char",
                .rindex = "rindex for bytearray: substring not found",
            },
            else => unreachable,
        };

        // A KeyError for sub, which index or rindex did not find
        fn raiseNotFound(sub: *T, comptime message: []const u8) noreturn {
            const text = struct {
                const static = common.staticStr(message);
            };
            const show = switch (T) {
                Str => &c.B_ShowD_strG_witness,
                Bytes => &c.B_ShowD_bytesG_witness,
                Bytearray => &c.B_ShowD_bytearrayG_witness,
                else => unreachable,
            };
            c.B_KeyError_raise(show.*, sub, @constCast(&text.static));
        }

        // The index of the char at offset m in s, from b to e, the offsets
        // of the chars at r.start and r.end, counted from the nearer of them
        inline fn matchIndex(s: *T, r: Range, b: usize, e: usize, m: usize) i64 {
            if (m - b <= e - m)
                return r.start + charsBetween(s, b, m);
            return r.end - charsBetween(s, m, e);
        }

        // The offsets in s, a node, of the chars at r.start and r.end
        inline fn nodeByteRange(s: *T, r: Range) [2]usize {
            const e = if (r.end == length(s)) sizeOf(s) else nodeCharOffset(s, r.end);
            return .{ nodeCharOffset(s, r.start), e };
        }

        // Whether a search for sub reads a node in place: sub is flat and
        // holds at most the copy limit. A search for a longer pattern
        // flattens the node, as a search through its leaves would carry
        // more bytes from leaf to leaf than a flatten copies.
        inline fn streams(sub: *T) bool {
            return !isNode(sub) and sub.nbytes <= copy_limit;
        }

        fn nodeFind(s: *T, sub: *T, start: i64, end: i64) i64 {
            if (!isNode(s) or !streams(sub))
                return find(flat(s), flat(sub), start, end);
            const r = searchRange(s, start, end) orelse return -1;
            if (r.end < r.start)
                return -1;
            if (sub.nbytes == 0)
                return r.start;
            const b, const e = nodeByteRange(s, r);
            if (e - b < data(sub).len)
                return -1;
            var pat: Bmh = undefined;
            pat.init(data(sub));
            var first = First{};
            scan(s, b, e, &pat, &first);
            return nodeCharIndex(s, first.at orelse return -1);
        }

        fn nodeRfind(s: *T, sub: *T, start: i64, end: i64) i64 {
            if (!isNode(s) or !streams(sub))
                return rfind(flat(s), flat(sub), start, end);
            const r = searchRange(s, start, end) orelse return -1;
            if (r.end < r.start)
                return -1;
            if (sub.nbytes == 0)
                return r.end;
            const b, const e = nodeByteRange(s, r);
            if (e - b < data(sub).len)
                return -1;
            var pat: Rbmh = undefined;
            pat.init(data(sub));
            return nodeCharIndex(s, lastMatch(s, b, e, &pat) orelse return -1);
        }

        // The matches of sub, flat and of 1 to copy_limit bytes, that do not
        // overlap in the bytes of s, a node, from offset b to offset e. Out
        // of line, for its walk: see Walk.
        noinline fn nodeMatches(s: *T, sub: *T, b: usize, e: usize) u64 {
            if (e - b < data(sub).len)
                return 0;
            if (sub.nbytes > 1) {
                var pat: Bmh = undefined;
                pat.init(data(sub));
                var counter = Counter{};
                scan(s, b, e, &pat, &counter);
                return counter.n;
            }
            // Matches of one byte, counted leaf by leaf
            var w: Walk(T, true) = undefined;
            const first = w.start(s, b);
            var leaf = first[0];
            var lb = b - first[1];
            var pos = b;
            var n: u64 = 0;
            while (true) {
                const k = @min(data(leaf).len - lb, e - pos);
                n += simd.countByte(bytesOf(leaf) + lb, k, bytesOf(sub)[0]);
                pos += k;
                if (pos == e)
                    return n;
                leaf = w.next().?;
                lb = 0;
            }
        }

        fn nodeCount(s: *T, sub: *T, start: i64, end: i64) i64 {
            if (!isNode(s) or !streams(sub))
                return count(flat(s), flat(sub), start, end);
            const r = searchRange(s, start, end) orelse return 0;
            if (sub.nbytes == 0)
                return @max(r.end - r.start + 1, 0);
            if (r.end <= r.start)
                return 0;
            const b, const e = nodeByteRange(s, r);
            return @intCast(nodeMatches(s, sub, b, e));
        }

        // s or sub a node, compared in place
        fn nodeStartswith(s: *T, sub: *T, start: i64, end: i64) bool {
            const r = searchRange(s, start, end) orelse return false;
            if (r.end - r.start < length(sub))
                return false;
            const b = if (isNode(s)) nodeCharOffset(s, r.start) else charOffset(s, r.start);
            return sizeOf(s) - b >= sizeOf(sub) and eqlValueAt(s, b, sub);
        }

        fn nodeEndswith(s: *T, sub: *T, start: i64, end: i64) bool {
            const r = searchRange(s, start, end) orelse return false;
            if (r.end - r.start < length(sub))
                return false;
            const e = if (r.end == length(s)) sizeOf(s) else if (isNode(s)) nodeCharOffset(s, r.end) else charOffset(s, r.end);
            return e >= sizeOf(sub) and eqlValueAt(s, e - sizeOf(sub), sub);
        }

        pub fn find(s: *T, sub: *T, start: i64, end: i64) callconv(.c) i64 {
            if (nodes and (isNode(s) or isNode(sub)))
                return nodeFind(s, sub, start, end);
            const r = searchRange(s, start, end) orelse return -1;
            if (r.end < r.start)
                return -1;
            const b, const e = byteRange(s, r);
            const n = search(bytesOf(s)[b..e], data(sub)) orelse return -1;
            return matchIndex(s, r, b, e, b + n);
        }

        pub fn rfind(s: *T, sub: *T, start: i64, end: i64) callconv(.c) i64 {
            if (nodes and (isNode(s) or isNode(sub)))
                return nodeRfind(s, sub, start, end);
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
                raiseNotFound(sub, "index: substring not found");
            return n;
        }

        pub fn rindex(s: *T, sub: *T, start: i64, end: i64) callconv(.c) i64 {
            const n = rfind(s, sub, start, end);
            if (n < 0)
                raiseNotFound(sub, errors.rindex);
            return n;
        }

        // The number of occurrences of sub that do not overlap
        pub fn count(s: *T, sub: *T, start: i64, end: i64) callconv(.c) i64 {
            if (nodes and (isNode(s) or isNode(sub)))
                return nodeCount(s, sub, start, end);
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
            if (nodes and (isNode(s) or isNode(sub)))
                return nodeStartswith(s, sub, start, end);
            const r = searchRange(s, start, end) orelse return false;
            if (r.end - r.start < length(sub))
                return false;
            const b = charOffset(s, r.start);
            const n = data(sub).len;
            return data(s).len - b >= n and std.mem.eql(u8, bytesOf(s)[b..][0..n], data(sub));
        }

        pub fn endswith(s: *T, sub: *T, start: i64, end: i64) callconv(.c) bool {
            if (nodes and (isNode(s) or isNode(sub)))
                return nodeEndswith(s, sub, start, end);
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
            const left = sliceOf(s, 0, b, n);
            const mid = whole(sep);
            const right = sliceOf(s, b + data(sep).len, data(s).len, length(s) - n - length(sep));
            return tuple3(left, mid, right);
        }

        // partitionAt, of a node s and a flat sep
        fn nodePartitionAt(s: *T, sep: *T, b: usize) *Tuple {
            const n = nodeCharIndex(s, b);
            const left = nodeSlice(s, 0, b, n);
            const right = nodeSlice(s, b + data(sep).len, sizeOf(s), length(s) - n - length(sep));
            return tuple3(left, sep, right);
        }

        fn nodePartition(s: *T, sep: *T) *Tuple {
            if (!isNode(s) or !streams(sep))
                return partition(flat(s), flat(sep));
            var b: usize = 0;
            if (sep.nbytes > 0) {
                var pat: Bmh = undefined;
                pat.init(data(sep));
                var first = First{};
                if (sep.nbytes <= s.nbytes)
                    scan(s, 0, sizeOf(s), &pat, &first);
                b = first.at orelse return tuple3(s, empty(T), empty(T));
            }
            return nodePartitionAt(s, sep, b);
        }

        fn nodeRpartition(s: *T, sep: *T) *Tuple {
            if (!isNode(s) or !streams(sep))
                return rpartition(flat(s), flat(sep));
            var b = sizeOf(s);
            if (sep.nbytes > 0) {
                var pat: Rbmh = undefined;
                pat.init(data(sep));
                const at = if (sep.nbytes <= s.nbytes) lastMatch(s, 0, sizeOf(s), &pat) else null;
                b = at orelse return tuple3(empty(T), empty(T), s);
            }
            return nodePartitionAt(s, sep, b);
        }

        pub fn partition(s: *T, sep: *T) callconv(.c) *Tuple {
            if (nodes and (isNode(s) or isNode(sep)))
                return nodePartition(s, sep);
            const b = search(data(s), data(sep)) orelse
                return tuple3(whole(s), empty(T), empty(T));
            return partitionAt(s, sep, b);
        }

        pub fn rpartition(s: *T, sep: *T) callconv(.c) *Tuple {
            if (nodes and (isNode(s) or isNode(sep)))
                return nodeRpartition(s, sep);
            const b = rsearch(data(s), data(sep)) orelse
                return tuple3(empty(T), empty(T), whole(s));
            return partitionAt(s, sep, b);
        }

        // The matches of pat in s, a node, in order and not overlapping, as
        // a search of a flatten of s finds them, up to limit of them: the
        // number found and, with emit, a copy of s to out with rep in place
        // of each. A match inside a leaf is found in the leaf, as the flat
        // path finds it; a match that crosses the end of a leaf, in a copy
        // of the bytes around that end. Out of line, for its walk: see
        // Walk.
        noinline fn leafMatches(comptime emit: bool, s: *T, pat: *const Bmh, limit: i64, rep: []const u8, out: [*]u8) i64 {
            const m = pat.pat.len;
            const total = sizeOf(s);
            var found: i64 = 0;
            var w: Walk(T, true) = undefined;
            var leaf = w.start(s, 0)[0];
            var lstart: usize = 0;
            // The offset in s where the next match can start, which is the
            // next byte to copy, and the offset in out where that goes
            var p: usize = 0;
            var q: usize = 0;
            var around: [2 * copy_limit]u8 = undefined;
            while (true) {
                const src = data(leaf);
                const lend = lstart + src.len;
                if (p < lend) {
                    while (found < limit) {
                        const i = p - lstart;
                        const k = pat.search(src[i..]) orelse break;
                        // Matches often follow each other. The bytes before
                        // a match are copied, and p moves past them, only
                        // when there are some: a memcpy of nothing costs as
                        // much as the rest of the round, and p + k would make
                        // the next search wait for this one, which a
                        // predicted branch does not
                        if (k > 0) {
                            if (emit) {
                                @memcpy(out[q..][0..k], src[i..][0..k]);
                                q += k;
                            }
                            p += k;
                        }
                        if (emit) {
                            @memcpy(out[q..][0..rep.len], rep);
                            q += rep.len;
                        }
                        p += m;
                        found += 1;
                    }
                    // A match that starts in the last m - 1 bytes of the
                    // leaf and ends after it: its bytes are from b, where
                    // it can start, to e, where it ends at the latest, those
                    // after the leaf taken from the next one, or from the
                    // leaves after it when it is shorter. A match in them
                    // starts in the leaf, as e is, and ends after it, as the
                    // search of the leaf found none from p.
                    if (m > 1 and found < limit and p < lend and lend < total) {
                        const b = @max(p, lend -| (m - 1));
                        const e = @min(lend + (m - 1), total);
                        const t = lend - b;
                        @memcpy(around[0..t], src[b - lstart ..][0..t]);
                        const after = data(w.following().?);
                        if (after.len >= e - lend)
                            @memcpy(around[t .. e - b], after[0 .. e - lend])
                        else
                            copyRange(s, lend, e, around[t..].ptr);
                        if (pat.search(around[0 .. e - b])) |j| {
                            if (emit) {
                                const n = b + j - p;
                                @memcpy(out[q..][0..n], src[p - lstart ..][0..n]);
                                q += n;
                                @memcpy(out[q..][0..rep.len], rep);
                                q += rep.len;
                            }
                            p = b + j + m;
                            found += 1;
                        }
                    }
                    if (p < lend) {
                        if (emit) {
                            const n = lend - p;
                            @memcpy(out[q..][0..n], src[p - lstart ..][0..n]);
                            q += n;
                        }
                        p = lend;
                    }
                }
                if (!emit and found == limit)
                    return found;
                lstart = lend;
                leaf = w.next() orelse return found;
            }
        }

        // replace with s, old or new a node, which returns s itself when
        // nothing changes. A flat old of 1 to copy_limit bytes is searched
        // for in the leaves of s in place: the matches are counted, and the
        // leaves are then copied to the result with new, flattened once, in
        // place of each. Any other old is searched for in a flatten of s.
        fn nodeReplace(s: *T, old: *T, new: *T, maxreplace: ?*Int) *T {
            const limit = limitOf(maxreplace);
            if (limit == 0)
                return s;
            if (!isNode(s) or old.nbytes == 0 or !streams(old)) {
                const f = flat(s);
                const res = replace(f, flat(old), flat(new), maxreplace);
                return if (res == f) s else res;
            }
            var pat: Bmh = undefined;
            pat.init(data(old));
            // A byte is counted leaf by leaf with SIMD, as count counts it
            const times = if (old.nbytes == 1)
                @min(limit, @as(i64, @intCast(nodeMatches(s, old, 0, sizeOf(s)))))
            else
                leafMatches(false, s, &pat, limit, "", undefined);
            if (times == 0)
                return s;
            const growth = new.nbytes - old.nbytes;
            if (growth > 0 and times > @divTrunc(max_str_len - s.nbytes, growth))
                raiseTooLong();
            const nchars = length(s) + times * (length(new) - length(old));
            const res = unfilled(T, nchars, @intCast(s.nbytes + times * growth));
            _ = leafMatches(true, s, &pat, times, data(flat(new)), bytesOf(res));
            return res;
        }

        pub fn replace(s: *T, old: *T, new: *T, maxreplace: ?*Int) callconv(.c) *T {
            if (nodes and (isNode(s) or isNode(old) or isNode(new)))
                return nodeReplace(s, old, new, maxreplace);
            const limit = limitOf(maxreplace);
            if (limit == 0)
                return whole(s);
            var pat: Bmh = undefined;
            pat.init(data(old));
            // An empty old occurs before every char and at the end
            const found: i64 = if (old.nbytes == 0) length(s) + 1 else @intCast(pat.count(data(s)));
            const times = @min(limit, found);
            if (times == 0)
                return whole(s);
            // The result can be far longer than the input. The count times
            // the growth of each replacement could overflow, so the count is
            // checked against how many replacements fit instead.
            const growth = new.nbytes - old.nbytes;
            if (growth > 0 and times > @divTrunc(max_str_len - s.nbytes, growth))
                raiseTooLong();
            const nchars = length(s) + times * (length(new) - length(old));
            const res = unfilled(T, nchars, @intCast(s.nbytes + times * growth));
            const src = data(s);
            const out = data(res);
            var p: usize = 0;
            var q: usize = 0;
            for (0..@intCast(times)) |i| {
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
                    res.append(slicePart(s, i, len));
                    break;
                }
                const b = i;
                while (i < len) {
                    const n = if (one_byte) 1 else byteLength(p[i]);
                    if (isSpace(kind, p + i, n))
                        break;
                    i += n;
                }
                res.append(slicePart(s, b, i));
                words += 1;
            }
            return res;
        }

        // The words of s, a node, as splitWhitespace finds them, read leaf
        // by leaf. Out of line, for its walk, which it clears: see Walk.
        noinline fn nodeSplitWhitespace(s: *T, maxs: i64) *List {
            var w: Walk(T, true) = undefined;
            w.clear();
            const res = newList(0);
            const len = sizeOf(s);
            var words: i64 = 0;
            // The offset of the start of the word in progress
            var word: ?usize = null;
            var leaf: ?*T = w.start(s, 0)[0];
            var off: usize = 0;
            while (leaf) |x| : (leaf = w.next()) {
                const p = bytesOf(x);
                const n = data(x).len;
                const one_byte = oneByteChars(x);
                var i: usize = 0;
                while (i < n) {
                    const k = if (one_byte) 1 else byteLength(p[i]);
                    const space = isSpace(kind, p + i, k);
                    if (word) |b| {
                        if (space) {
                            res.append(nodeSlice(s, b, off + i, null));
                            words += 1;
                            word = null;
                        }
                    } else if (!space) {
                        if (words == maxs) {
                            res.append(nodeSlice(s, off + i, len, null));
                            return res;
                        }
                        word = off + i;
                    }
                    i += k;
                }
                off += n;
            }
            if (word) |b|
                res.append(nodeSlice(s, b, len, null));
            return res;
        }

        // The context of scan in split: each match ends a piece
        const Splitter = struct {
            s: *T,
            res: *List,
            // The start of the next piece
            b: usize,
            seplen: usize,
            // The splits that may follow
            left: i64,

            // found allocates each piece
            pub const allocates = true;

            fn found(self: *Splitter, p: usize) bool {
                self.res.append(nodeSlice(self.s, self.b, p, null));
                self.b = p + self.seplen;
                self.left -= 1;
                return self.left > 0;
            }
        };

        // split, of a node s by a sep that streams. The pattern is on the
        // stack while found allocates, so its skip table, which a pattern
        // of one byte leaves unfilled, is zeroed first. Out of line, for
        // the pattern: see Walk.
        noinline fn nodeSplit(s: *T, sep: *T, maxs: i64) *List {
            var pat: Bmh = undefined;
            pat.skip = @splat(0);
            pat.init(data(sep));
            const res = newList(0);
            var sp = Splitter{ .s = s, .res = res, .b = 0, .seplen = data(sep).len, .left = maxs };
            if (maxs > 0 and sep.nbytes <= s.nbytes)
                scan(s, 0, sizeOf(s), &pat, &sp);
            res.append(nodeSlice(s, sp.b, sizeOf(s), null));
            return res;
        }

        pub fn split(s: *T, sep: ?*T, maxsplit: ?*Int) callconv(.c) *List {
            const maxs = limitOf(maxsplit);
            if (nodes and isNode(s) and sep == null)
                return nodeSplitWhitespace(s, maxs);
            const sp = sep orelse return if (oneByteChars(s))
                splitWhitespace(true, s, maxs)
            else
                splitWhitespace(false, s, maxs);
            if (sp.nbytes == 0)
                raiseValueError(errors.separator);
            if (nodes and (isNode(s) or isNode(sp))) {
                if (isNode(s) and streams(sp))
                    return nodeSplit(s, sp, maxs);
                return split(flat(s), flat(sp), maxsplit);
            }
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
                first[n] = slicePart(s, b, b + k);
                n += 1;
                b += k + seplen;
            }
            var more: usize = 0;
            if (n == first.len and maxs > n)
                more = @min(pat.count(text[b..]), @as(usize, @intCast(maxs)) - n);
            const res = newList(n + more + 1);
            for (first[0..n]) |piece|
                res.append(piece);
            for (0..more) |_| {
                const k = pat.search(text[b..]).?;
                res.append(slicePart(s, b, b + k));
                b += k + seplen;
            }
            res.append(slicePart(s, b, text.len));
            return res;
        }

        // splitlines, of a node s, read leaf by leaf. Out of line, for its
        // walk, which it clears: see Walk.
        noinline fn nodeSplitlines(s: *T, keep: bool) *List {
            var w: Walk(T, true) = undefined;
            w.clear();
            // Room for as many lines as there are \n, and one more if the
            // last line has none
            var lines: u64 = 0;
            var last: u8 = 0;
            var leaf: ?*T = w.start(s, 0)[0];
            while (leaf) |x| : (leaf = w.next()) {
                lines += simd.countByte(bytesOf(x), data(x).len, '\n');
                last = bytesOf(x)[data(x).len - 1];
            }
            const res = newList(lines + @intFromBool(last != '\n'));
            leaf = w.start(s, 0)[0];
            // The offset of the leaf in s, the offset in the leaf where the
            // search goes on, and the start of the line
            var off: usize = 0;
            var i: usize = 0;
            var b: usize = 0;
            while (leaf) |x| : (leaf = w.next()) {
                const p = bytesOf(x);
                const n = data(x).len;
                while (i < n) {
                    const k = i + simd.findLineBreak(p + i, n - i, kind);
                    if (k == n)
                        break;
                    // \r\n ends a line as one, also when the \n starts the
                    // next leaf
                    const lf = if (k + 1 < n) p[k + 1] == '\n' else (w.peek() orelse 0) == '\n';
                    const brk: usize = if (p[k] == '\r' and lf) 2 else 1;
                    res.append(nodeSlice(s, b, off + k + if (keep) brk else 0, null));
                    b = off + k + brk;
                    i = k + brk;
                }
                i = if (i > n) i - n else 0;
                off += n;
            }
            if (b < sizeOf(s))
                res.append(nodeSlice(s, b, sizeOf(s), null));
            return res;
        }

        pub fn splitlines(s: *T, keepends: ?*Bool) callconv(.c) *List {
            const keep = if (keepends) |k| k.val else false;
            if (nodes and isNode(s))
                return nodeSplitlines(s, keep);
            const text = data(s);
            if (text.len == 0)
                return List.sized(0);
            // Every \n ends a line, alone or after \r. The list is made with
            // room for as many lines as there are \n, and one more if the
            // last line has none.
            const res = newList(simd.countByte(text.ptr, text.len, '\n') + @intFromBool(text[text.len - 1] != '\n'));
            // The start of the line
            var b: usize = 0;
            while (b < text.len) {
                const i = b + simd.findLineBreak(text.ptr + b, text.len - b, kind);
                if (i == text.len) {
                    res.append(slicePart(s, b, i));
                    break;
                }
                // The line breaks are ASCII, one byte each. \r\n ends a line
                // as one.
                const brk: usize = if (text[i] == '\r' and i + 1 < text.len and text[i + 1] == '\n') 2 else 1;
                res.append(slicePart(s, b, if (keep) i + brk else i));
                b = i + brk;
            }
            return res;
        }

        pub fn join(s: *T, wit: ?*Iterable, iterable: Word) callconv(.c) *T {
            const parts: []const *T = @ptrCast(partsOf(wit, iterable));
            if (parts.len == 0)
                return empty(T);
            if (parts.len == 1)
                return whole(parts[0]);
            // A str or bytes is one concatenation of the parts and the
            // separators, with nodes past the copy limit
            if (nodes)
                return Nodes(T).join(s, parts);
            // The total is checked as it grows by a part and a separator, so
            // it can't overflow before it is checked
            var nchars = length(parts[0]);
            var nbytes = parts[0].nbytes;
            for (parts[1..]) |x| {
                nchars += length(s) + length(x);
                nbytes += s.nbytes + x.nbytes;
                checkLen(nbytes);
            }
            const res = unfilled(T, nchars, @intCast(nbytes));
            const out = data(res);
            const sep = data(s);
            copyAll(parts[0], out.ptr);
            var q = sizeOf(parts[0]);
            for (parts[1..]) |x| {
                // Most separators are one byte, which needs no call of memcpy
                if (sep.len == 1) {
                    out[q] = sep[0];
                } else {
                    @memcpy(out[q..][0..sep.len], sep);
                }
                q += sep.len;
                copyAll(x, out.ptr + q);
                q += sizeOf(x);
            }
            return res;
        }

        // The number of bytes of the char that starts with byte ch
        inline fn charLength(ch: u8) usize {
            return if (T == Str) byteLength(ch) else 1;
        }

        inline fn stripSet(cs: ?*T) CharSet {
            return if (cs) |chars| CharSet.init(flat(chars)) else whitespace;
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
                var k = i - 1;
                if (T == Str) {
                    while (bytesOf(s)[k] >> 6 == 2)
                        k -= 1;
                }
                if (!set.has(bytesOf(s) + k, i - k))
                    break;
                i = k;
            }
            return i;
        }

        // The chars of s from offset b to offset e, which are usually near
        // the ends of s, so that the chars outside them are counted
        inline fn stripped(s: *T, b: usize, e: usize) *T {
            return sliceOf(s, b, e, length(s) - charsBetween(s, 0, b) - charsBetween(s, e, data(s).len));
        }

        // The offset in s, a node, of its first char that is not in set,
        // or its length if every char is. Out of line, for its walk: see
        // Walk.
        noinline fn nodeStripStart(s: *T, set: *const CharSet) usize {
            var w: Walk(T, true) = undefined;
            var leaf: ?*T = w.start(s, 0)[0];
            var off: usize = 0;
            while (leaf) |x| : (leaf = w.next()) {
                const n = data(x).len;
                const i = stripStart(x, 0, n, set);
                if (i < n)
                    return off + i;
                off += n;
            }
            return off;
        }

        // The offset in s, a node, after its last char that is not in set,
        // or 0 if every char is. Out of line, for its walk: see Walk.
        noinline fn nodeStripEnd(s: *T, set: *const CharSet) usize {
            var w: Walk(T, false) = undefined;
            var leaf: ?*T = w.start(s, sizeOf(s) - 1)[0];
            var end = sizeOf(s);
            while (leaf) |x| : (leaf = w.next()) {
                const n = data(x).len;
                const i = stripEnd(x, 0, n, set);
                if (i > 0)
                    return end - n + i;
                end -= n;
            }
            return 0;
        }

        pub fn lstrip(s: *T, cs: ?*T) callconv(.c) *T {
            const set = stripSet(cs);
            if (nodes and isNode(s))
                return nodeSlice(s, nodeStripStart(s, &set), sizeOf(s), null);
            const len = data(s).len;
            return stripped(s, stripStart(s, 0, len, &set), len);
        }

        pub fn rstrip(s: *T, cs: ?*T) callconv(.c) *T {
            const set = stripSet(cs);
            if (nodes and isNode(s))
                return nodeSlice(s, 0, nodeStripEnd(s, &set), null);
            return stripped(s, 0, stripEnd(s, 0, data(s).len, &set));
        }

        pub fn strip(s: *T, cs: ?*T) callconv(.c) *T {
            const set = stripSet(cs);
            if (nodes and isNode(s)) {
                const e = nodeStripEnd(s, &set);
                if (e == 0)
                    return empty(T);
                return nodeSlice(s, nodeStripStart(s, &set), e, null);
            }
            const e = stripEnd(s, 0, data(s).len, &set);
            return stripped(s, stripStart(s, 0, e, &set), e);
        }

        // The fill char of center, ljust and rjust: space, or the one char
        // of fill
        inline fn fillChar(fill: ?*T, comptime message: []const u8) []const u8 {
            const f = fill orelse return " ";
            if (length(f) != 1)
                raiseValueError(message);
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
                raiseTooLong();
            const res = unfilled(T, width, @intCast(s.nbytes + n * size));
            const out = data(res);
            const b: usize = @intCast(left * size);
            const e = b + sizeOf(s);
            fillWith(out[0..b], f);
            copyAll(s, out.ptr + b);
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
            const f = fillChar(fill, "rjust: fill string not single char");
            if (width <= length(s))
                return whole(s);
            return pad(s, width, f, width - length(s));
        }

        pub fn zfill(s: *T, width: i64) callconv(.c) *T {
            if (width <= length(s))
                return whole(s);
            if (nodes and isNode(s))
                return zfill(flat(s), width);
            const n = width - length(s);
            // n is checked on its own first, so the sum can't overflow
            if (n > max_str_len or s.nbytes + n > max_str_len)
                raiseTooLong();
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
                    const ch = bytesOf(s)[k];
                    if (ch == '\t' or ch == '\n' or ch == '\r')
                        break;
                }
                if (k - i > max_str_len - @as(i64, @intCast(len)))
                    raiseValueError("expandtabs: result too long");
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
                    raiseValueError("expandtabs: result too long");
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
            if (nodes and isNode(s)) {
                const f = flat(s);
                const res = expandtabs(f, tabsize);
                return if (res == f) s else res;
            }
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
            const ch = if (k == 0) p[0] else mapAscii(first, p[0]);
            if (T != Bytearray and ch == p[0] and !simd.hasLetter(p + k, len - k, lo))
                return s;
            const res = unfilled(T, length(s), len);
            bytesOf(res)[0] = ch;
            simd.swapLetters(bytesOf(res) + k, p + k, len - k, lo);
            return res;
        }

        // The result of a case method on s, a node, which reads a flatten
        // of s: s itself when it returns the flatten unchanged
        inline fn mappedNode(s: *T, comptime method: fn (*T) callconv(.c) *T) *T {
            const f = flat(s);
            const res = method(f);
            return if (res == f) s else res;
        }

        pub fn upper(s: *T) callconv(.c) *T {
            if (nodes and isNode(s))
                return mappedNode(s, upper);
            return mapped(s, .upper, .upper);
        }

        pub fn lower(s: *T) callconv(.c) *T {
            if (nodes and isNode(s))
                return mappedNode(s, lower);
            return mapped(s, .lower, .lower);
        }

        pub fn capitalize(s: *T) callconv(.c) *T {
            if (nodes and isNode(s))
                return mappedNode(s, capitalize);
            return mapped(s, .title, .lower);
        }

        // Whether every char of s, a node, is in class, read leaf by leaf
        fn leavesInClass(comptime class: CharClass, s: *T) bool {
            var w: Walk(T, true) = undefined;
            var leaf: ?*T = w.start(s, 0)[0];
            while (leaf) |x| : (leaf = w.next()) {
                if (!allInClass(class, x))
                    return false;
            }
            return true;
        }

        // Whether s has chars and every one of them is in class
        inline fn allInClass(comptime class: CharClass, s: *T) bool {
            if (nodes and isNode(s))
                return leavesInClass(class, s);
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
            if (T == Str)
                return oneByteChars(s);
            if (nodes and isNode(s)) {
                var w: Walk(T, true) = undefined;
                var leaf: ?*T = w.start(s, 0)[0];
                while (leaf) |x| : (leaf = w.next()) {
                    if (!simd.isAscii(bytesOf(x), data(x).len))
                        return false;
                }
                return true;
            }
            return simd.isAscii(bytesOf(s), data(s).len);
        }

        // Whether no char of s, which is flat, has the case bad, with
        // cased set when one has the other case, upper case including
        // title case
        inline fn noCase(s: *T, comptime bad: Case, cased: *bool) bool {
            const text = data(s);
            if (oneByteChars(s)) {
                const bad_from: u8 = if (bad == .upper) 'A' else 'a';
                if (simd.hasLetter(bytesOf(s), text.len, bad_from))
                    return false;
                cased.* = cased.* or simd.hasLetter(bytesOf(s), text.len, bad_from ^ 0x20);
                return true;
            }
            var i: usize = 0;
            while (i < text.len) {
                const n = charLength(text[i]);
                const case = caseOf(bytesOf(s) + i, n);
                if (case == bad)
                    return false;
                if (case != .none)
                    cased.* = true;
                i += n;
            }
            return true;
        }

        // Whether s has a char of a case and none of the case bad, read leaf
        // by leaf when s is a node
        fn onlyCase(s: *T, comptime bad: Case) bool {
            var cased = false;
            if (nodes and isNode(s)) {
                var w: Walk(T, true) = undefined;
                var leaf: ?*T = w.start(s, 0)[0];
                while (leaf) |x| : (leaf = w.next()) {
                    if (!noCase(x, bad, &cased))
                        return false;
                }
                return cased;
            }
            return noCase(s, bad, &cased) and cased;
        }

        pub fn islower(s: *T) callconv(.c) bool {
            // A lower case letter and no upper case or title case one
            return onlyCase(s, .upper);
        }

        pub fn isupper(s: *T) callconv(.c) bool {
            // An upper case or title case letter and no lower case one
            return onlyCase(s, .lower);
        }

        // Where istitle is in s: whether a cased letter was seen, and
        // whether the last char was one
        const Title = struct { cased: bool = false, in_run: bool = false };

        // Whether the chars of s, which is flat, keep the runs of cased
        // letters of istitle, from state t on
        inline fn titleRuns(s: *T, t: *Title) bool {
            const text = data(s);
            var i: usize = 0;
            while (i < text.len) {
                const n = charLength(text[i]);
                switch (caseOf(bytesOf(s) + i, n)) {
                    .upper => {
                        if (t.in_run)
                            return false;
                        t.cased = true;
                        t.in_run = true;
                    },
                    .lower => {
                        if (!t.in_run)
                            return false;
                        t.cased = true;
                    },
                    .none => t.in_run = false,
                }
                i += n;
            }
            return true;
        }

        pub fn istitle(s: *T) callconv(.c) bool {
            // A cased letter, and every run of them starts with its only
            // upper case or title case letter
            var t = Title{};
            if (nodes and isNode(s)) {
                var w: Walk(T, true) = undefined;
                var leaf: ?*T = w.start(s, 0)[0];
                while (leaf) |x| : (leaf = w.next()) {
                    if (!titleRuns(x, &t))
                        return false;
                }
                return t.cased;
            }
            return titleRuns(s, &t) and t.cased;
        }

        // What generated code calls for a value without a witness

        pub fn @"bool"(s: *T) callconv(.c) bool {
            return s.nbytes > 0;
        }

        // The order of the bytes of a and b, which does not follow the
        // conventions of any locale
        pub fn compare(a: *T, b: *T) callconv(.c) c_int {
            if (nodes and (isNode(a) or isNode(b)))
                return orderLeaves(a, b);
            const order = c.memcmp(bytesOf(a), bytesOf(b), @min(sizeOf(a), sizeOf(b)));
            if (order != 0)
                return order;
            return @as(c_int, @intFromBool(a.nbytes > b.nbytes)) - @intFromBool(a.nbytes < b.nbytes);
        }

        pub fn lt(a: *T, b: *T) callconv(.c) bool {
            return compare(a, b) < 0;
        }

        pub fn eql(a: *T, b: *T) callconv(.c) bool {
            if (a == b)
                return true;
            if (a.nbytes != b.nbytes)
                return false;
            if (nodes and (isNode(a) or isNode(b)))
                return orderLeaves(a, b) == 0;
            return eqlBytes(data(a), data(b));
        }

        pub fn hash(s: *T, h: *Hasher) callconv(.c) ?*NoneType {
            addToHash(s, h.wyhash);
            return null;
        }

        pub fn getslice(s: *T, slc: *Slice) callconv(.c) *T {
            const part = slc.of(length(s));
            const start, const step, const slen = .{ part.start, part.step, part.len };
            if (slen == 0)
                return empty(T);
            // A node is sliced over its subtrees, or flattened for a slice
            // with a step
            if (T != Bytearray and isNode(s)) {
                if (step != 1)
                    return getslice(flat(s), slc);
                return nodeSlice(s, nodeCharOffset(s, start), nodeCharOffset(s, start + slen), slen);
            }
            const p = bytesOf(s);
            var t = charOffset(s, start);
            // A contiguous run of chars: of a str or bytes, from view_min
            // bytes up, a view, and else a copy in one go
            if (step == 1)
                return sliceOf(s, t, charOffsetAfter(s, t, start, start + slen), slen);
            const n: usize = @intCast(slen);
            if (oneByteChars(s)) {
                const res = unfilled(T, slen, n);
                for (data(res), 0..) |*x, j|
                    x.* = p[part.at(j)];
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
            const len = sizeOf(s);
            const nbytes = repeatedLen(s, n);
            // Past twice the copy limit, a str or bytes is a tree of nodes
            // over one shared unit, so s is flat below it
            if (T != Bytearray and nbytes > 2 * copy_limit)
                return Nodes(T).repeated(s, @intCast(n));
            const res = unfilled(T, length(s) * n, nbytes);
            const out = data(res);
            if (len == 1) {
                setBytes(out, bytesOf(s)[0]);
                return res;
            }
            copyAll(s, out.ptr);
            repeat(out, len);
            return res;
        }
    };
}

// The methods that only bytes and bytearray have, as those of Shared
fn ByteMethods(comptime T: type) type {
    return struct {
        pub fn isdigit(s: *T) callconv(.c) bool {
            return Shared(T).allInClass(.decimal, s);
        }

        pub fn hex(s: *T) callconv(.c) *Str {
            const text = data(flat(s));
            if (text.len == 0)
                return empty(Str);
            const n = 2 * text.len;
            checkLen(@intCast(n));
            const res = unfilled(Str, @intCast(n), n);
            simd.hexEncode(bytesOf(res), text.ptr, text.len);
            return res;
        }

        pub fn from_hex(s: *Str) callconv(.c) *T {
            const text = data(flat(s));
            if (text.len % 2 != 0)
                raiseValueError("from_hex: hex string must have even length");
            if (text.len == 0)
                return empty(T);
            const n = text.len / 2;
            const res = unfilled(T, @intCast(n), n);
            if (!simd.hexDecode(bytesOf(res), text.ptr, n))
                raiseValueError("from_hex: invalid hex character");
            return res;
        }
    };
}

// Values of iterables /////////////////////////////////////////////////////////

// The class of a Collection witness
const CollectionClass = extern struct {
    class: Class,
    __init__: ?*const anyopaque,
    __serialize__: ?*const anyopaque,
    __deserialize__: ?*const anyopaque,
    __iter__: ?*const anyopaque,
    __fromiter__: ?*const anyopaque,
    __len__: *const fn (*Iterable, Word) callconv(.c) i64,

    pub const c_name = "struct B_CollectionG_class";
    pub const c_fields = .{ .class = "" };
};

// The values of an iterable of ints as bytes, for a new bytes or bytearray.
// They are written into its final memory, whose first header bytes are left
// for the header of a block. A Collection tells the capacity to start with;
// the iterator determines the length. Unknown or underestimated sizes grow
// geometrically, and no temporary list holds the boxed ints.
const Values = struct {
    memory: ?[*]u8 = null,
    header: usize,
    len: usize = 0,
    capacity: usize = 0,

    const max: usize = @intCast(max_str_len);

    // None for a null wit or iterable
    fn of(wit: ?*Iterable, iterable: Word, header: usize) Values {
        var values = Values{ .header = header };
        if (wit) |w| if (iterable) |x| values.fill(w, x);
        if (values.memory == null)
            values.resize(0);
        return values;
    }

    inline fn items(values: *const Values) [*]u8 {
        return values.memory.? + values.header;
    }

    fn resize(values: *Values, capacity: usize) void {
        values.memory = resized(values.memory, values.header + capacity);
        values.capacity = capacity;
    }

    fn fill(values: *Values, wit: *Iterable, iterable: *anyopaque) void {
        if (common.isInstance(iterable, &c.B_arrayG_methods)) {
            const array: *Array = @ptrCast(@alignCast(iterable));
            if (array.kind == .int)
                return values.fillFromArray(array);
        }
        if (common.isInstance(wit, &c.B_CollectionG_methods)) {
            const class: *const CollectionClass = @ptrCast(wit.class);
            const n = class.__len__(wit, iterable);
            if (n < 0)
                raiseValueError("collection length must be non-negative");
            checkLen(n);
            values.resize(@intCast(n));
        }
        const it = wit.iter(iterable);
        // In a register: a count in values is stored before each call of next
        // and loaded after it
        var len: usize = 0;
        while (it.next()) |x| : (len += 1) {
            const value = valueOf(int.value(i64, x.?));
            if (len == values.capacity)
                values.grow();
            values.items()[len] = value;
        }
        values.len = len;
    }

    fn fillFromArray(values: *Values, array: *Array) void {
        checkLen(array.length);
        values.resize(@intCast(array.length));
        values.len = values.capacity;
        for (values.items()[0..values.len], 0..) |*out, i|
            out.* = valueOf(@bitCast(array.data.?[i]));
    }

    inline fn valueOf(n: i64) u8 {
        return byteOf(n, "bytes constructor: element outside [0..255]");
    }

    noinline fn grow(values: *Values) void {
        if (values.capacity == max)
            raiseTooLong();
        values.resize(if (values.capacity == 0) 16 else @min(2 * values.capacity, max));
    }
};

// The elements of iterable, in one run of memory for the two passes of join
// over them. Those of a list, and those of an ilist that lie in one array,
// are read where they are.
fn partsOf(wit: ?*Iterable, iterable: Word) []const Word {
    if (iterable) |x| {
        if (wit == c.B_CollectionD_SequenceD_listG_witness)
            return @as(*List, @ptrCast(@alignCast(x))).elements();
        if (wit == c.B_CollectionD_ISequenceD_ilistG_witness)
            return @as(*List, @ptrCast(ilist_tree.contiguous(@ptrCast(@alignCast(x))))).elements();
    }
    return List.new(wit, iterable).elements();
}

// Iterators ///////////////////////////////////////////////////////////////////

const IteratorD_str = LeafIterator(Str);
const IteratorD_bytes = LeafIterator(Bytes);

// An iterator over src, a str or bytes. nxt is the offset of its next char.
// The leaf of src that ends at offset leaf_end, a flat src being its own leaf,
// holds the byte at offset i at address base + i: base is the address of the
// leaf's bytes less the offset of the leaf in src. It is an integer, which
// the collector does not follow, as src holds the leaf. leaf_end is 0 until
// the first char is read.
fn LeafIterator(comptime T: type) type {
    return extern struct {
        const Self = @This();

        class: *const Methods = &methods,
        src: *T,
        nxt: i64 = 0,
        leaf_end: i64 = 0,
        base: usize = 0,

        const acton_name = "B_IteratorD_" ++ nameOf(T);
        pub const c_name = "struct " ++ acton_name;

        const Methods = common.IteratorClass(Self, T);

        fn new(src: *T) callconv(.c) *Self {
            return common.newIn(.class, Self{ .src = src });
        }

        fn __init__(it: *Self, src: *T) callconv(.c) void {
            it.src = src;
            it.nxt = 0;
            it.leaf_end = 0;
            it.base = 0;
        }

        // The iterator that generated code has memory for
        fn initAt(it: *Self, src: *T) callconv(.c) *Iterator {
            it.class = &methods;
            it.__init__(src);
            return @ptrCast(it);
        }

        // A leaf holds whole chars
        fn __next__(it: *Self, out: *Word) callconv(.c) bool {
            const nxt = it.nxt;
            if (nxt >= it.leaf_end and !it.findLeaf())
                return false;
            const p: [*]const u8 = @ptrFromInt(it.base +% @as(usize, @intCast(nxt)));
            if (T == Bytes) {
                it.nxt = nxt + 1;
                out.* = int.boxed(@as(i64, p[0]));
            } else if (p[0] < 0x80) {
                // A branch, so that the next call need not wait for the load
                // of p[0] to know its offset
                it.nxt = nxt + 1;
                out.* = asciiChar(p[0]);
            } else {
                const n = byteLength(p[0]);
                it.nxt = nxt + @as(i64, @intCast(n));
                out.* = longChar(p, n);
            }
            return true;
        }

        // Whether src has a byte at offset nxt, and if so, the leaf that
        // holds it set in leaf_end and base
        fn findLeaf(it: *Self) bool {
            if (it.nxt >= it.src.nbytes)
                return false;
            const leaf, const start = leafOfByte(it.src, @intCast(it.nxt));
            it.leaf_end = @as(i64, @intCast(start)) + leaf.nbytes;
            it.base = @intFromPtr(bytesOf(leaf)) -% start;
            return true;
        }

        fn __serialize__(it: *Self, state: *State) callconv(.c) void {
            common.stepSerialize(it.src, state);
            common.stepSerialize(int.boxed(it.nxt), state);
        }

        fn __deserialize__(restored: ?*Self, state: *State) callconv(.c) *Self {
            const it = restored orelse it: {
                const it = common.cleared(Self, .class, &methods);
                dict.register(it, state);
                break :it it;
            };
            wbar.store(&it.src, @ptrCast(@alignCast(common.stepDeserialize(state).?)));
            it.nxt = dict.unboxed(state).val;
            it.leaf_end = 0;
            it.base = 0;
            return it;
        }

        var methods: Methods = .{
            .class = .{ .name = acton_name, .descriptor = common.descriptor(Self), .superclass = &c.B_IteratorG_methods },
            .__init__ = &__init__,
            .__serialize__ = &__serialize__,
            .__deserialize__ = &__deserialize__,
            .__next__ = &__next__,
        };
    };
}

const IteratorD_bytearray = extern struct {
    class: *const Methods = &methods,
    src: *Bytearray,
    nxt: i64 = 0,

    pub const c_name = "struct B_IteratorD_bytearray";

    const Methods = common.IteratorClass(IteratorD_bytearray, Bytearray);

    fn new(src: *Bytearray) callconv(.c) *IteratorD_bytearray {
        return common.new(IteratorD_bytearray{ .src = src });
    }

    fn __init__(it: *IteratorD_bytearray, src: *Bytearray) callconv(.c) void {
        it.src = src;
        it.nxt = 0;
    }

    fn initAt(it: *IteratorD_bytearray, src: *Bytearray) callconv(.c) *Iterator {
        it.class = &methods;
        it.__init__(src);
        return @ptrCast(it);
    }

    // Reads the length and the bytes on every step: the body of the loop can
    // change the bytearray
    fn __next__(it: *IteratorD_bytearray, out: *Word) callconv(.c) bool {
        if (it.nxt >= it.src.nbytes)
            return false;
        out.* = int.boxed(@as(i64, it.src.str[@intCast(it.nxt)]));
        it.nxt += 1;
        return true;
    }

    fn __serialize__(it: *IteratorD_bytearray, state: *State) callconv(.c) void {
        common.stepSerialize(it.src, state);
        common.stepSerialize(int.boxed(it.nxt), state);
    }

    fn __deserialize__(restored: ?*IteratorD_bytearray, state: *State) callconv(.c) *IteratorD_bytearray {
        const it = restored orelse it: {
            const it = common.cleared(IteratorD_bytearray, common.kindOf(IteratorD_bytearray), &methods);
            dict.register(it, state);
            break :it it;
        };
        wbar.store(&it.src, @ptrCast(@alignCast(common.stepDeserialize(state).?)));
        it.nxt = dict.unboxed(state).val;
        return it;
    }

    var methods: Methods = .{
        .class = .{ .name = "B_IteratorD_bytearray", .descriptor = common.descriptor(IteratorD_bytearray), .superclass = &c.B_IteratorG_methods },
        .__init__ = &__init__,
        .__serialize__ = &__serialize__,
        .__deserialize__ = &__deserialize__,
        .__next__ = &__next__,
    };
};

// The protocols ///////////////////////////////////////////////////////////////

// The Acton name of T, a str, bytes or bytearray
fn nameOf(comptime T: type) []const u8 {
    return T.c_name["struct B_".len..];
}

fn ShowD(comptime T: type) type {
    return opaque {
        const Self = @This();
        pub const c_name = "struct B_ShowD_" ++ nameOf(T);

        pub fn __str__(_: ?*Self, s: *T) callconv(.c) *Str {
            return if (T == Bytearray) s.toStr() else s.str();
        }

        pub fn __repr__(_: ?*Self, s: *T) callconv(.c) *Str {
            return T.repr(s);
        }
    };
}

fn BoolD(comptime T: type) type {
    return opaque {
        const Self = @This();
        pub const c_name = "struct B_BoolD_" ++ nameOf(T);

        pub fn __bool__(_: ?*Self, s: *T) callconv(.c) bool {
            return s.bool();
        }
    };
}

fn OrdD(comptime T: type) type {
    return opaque {
        const Self = @This();
        pub const c_name = "struct B_OrdD_" ++ nameOf(T);

        pub fn __eq__(_: ?*Self, a: *T, b: *T) callconv(.c) bool {
            return a.eql(b);
        }

        pub fn __lt__(_: ?*Self, a: *T, b: *T) callconv(.c) bool {
            return a.lt(b);
        }
    };
}

fn HashableD(comptime T: type) type {
    return opaque {
        const Self = @This();
        pub const c_name = "struct B_HashableD_" ++ nameOf(T);

        pub fn hash(_: ?*Self, s: *T, h: *Hasher) callconv(.c) ?*NoneType {
            return s.hash(h);
        }
    };
}

fn TimesD(comptime T: type) type {
    return opaque {
        const Self = @This();
        pub const c_name = "struct B_TimesD_" ++ nameOf(T);

        pub fn __add__(_: ?*Self, s: *T, t: *T) callconv(.c) *T {
            return s.add(t);
        }

        pub fn __zero__(_: ?*Self) callconv(.c) *T {
            return T.zero();
        }

        pub fn __mul__(_: ?*Self, s: *T, n: *Int) callconv(.c) *T {
            return s.mul(n.val);
        }
    };
}

const ContainerD_str = opaque {
    pub const c_name = "struct B_ContainerD_str";

    pub fn __iter__(_: ?*ContainerD_str, s: *Str) callconv(.c) *Iterator {
        return s.iter();
    }

    pub fn __fromiter__(_: ?*ContainerD_str, wit: ?*Iterable, iterable: Word) callconv(.c) *Str {
        return Str.fromiter(wit, iterable);
    }

    pub fn __len__(_: ?*ContainerD_str, s: *Str) callconv(.c) i64 {
        return s.nchars;
    }

    pub fn __contains__(_: ?*ContainerD_str, s: *Str, sub: *Str) callconv(.c) bool {
        return s.contains(sub);
    }

    pub fn __containsnot__(_: ?*ContainerD_str, s: *Str, sub: *Str) callconv(.c) bool {
        return !s.contains(sub);
    }
};

const ISliceableD_str = opaque {
    pub const c_name = "struct B_ISliceableD_str";

    pub fn __getitem__(_: ?*ISliceableD_str, s: *Str, i: *Int) callconv(.c) *Str {
        return s.getitem(i.val);
    }

    pub fn __getslice__(_: ?*ISliceableD_str, s: *Str, slc: *Slice) callconv(.c) *Str {
        return s.getslice(slc);
    }
};

const ContainerD_bytes = opaque {
    pub const c_name = "struct B_ContainerD_bytes";

    pub fn __iter__(_: ?*ContainerD_bytes, b: *Bytes) callconv(.c) *Iterator {
        return b.iter();
    }

    pub fn __fromiter__(_: ?*ContainerD_bytes, wit: ?*Iterable, iterable: Word) callconv(.c) *Bytes {
        return Bytes.new(wit, iterable);
    }

    pub fn __len__(_: ?*ContainerD_bytes, b: *Bytes) callconv(.c) i64 {
        return b.nbytes;
    }

    pub fn __contains__(_: ?*ContainerD_bytes, b: *Bytes, n: *Int) callconv(.c) bool {
        return b.contains(n.val);
    }

    pub fn __containsnot__(_: ?*ContainerD_bytes, b: *Bytes, n: *Int) callconv(.c) bool {
        return !b.contains(n.val);
    }
};

const ISliceableD_bytes = opaque {
    pub const c_name = "struct B_ISliceableD_bytes";

    pub fn __getitem__(_: ?*ISliceableD_bytes, b: *Bytes, i: *Int) callconv(.c) *Int {
        return boxedInt(b.getitem(i.val));
    }

    pub fn __getslice__(_: ?*ISliceableD_bytes, b: *Bytes, slc: *Slice) callconv(.c) *Bytes {
        return b.getslice(slc);
    }
};

inline fn boxedInt(n: i64) *Int {
    return @ptrCast(@alignCast(int.boxed(n)));
}

const ContainerD_bytearray = opaque {
    pub const c_name = "struct B_ContainerD_bytearray";

    pub fn __contains__(_: ?*ContainerD_bytearray, b: *Bytearray, n: *Int) callconv(.c) bool {
        return b.contains(n.val);
    }

    pub fn __containsnot__(_: ?*ContainerD_bytearray, b: *Bytearray, n: *Int) callconv(.c) bool {
        return !b.contains(n.val);
    }
};

const SequenceD_bytearray = opaque {
    pub const c_name = "struct B_SequenceD_bytearray";

    pub fn __getitem__(_: ?*SequenceD_bytearray, b: *Bytearray, i: *Int) callconv(.c) *Int {
        return boxedInt(b.getitem(i.val));
    }

    pub fn __getslice__(_: ?*SequenceD_bytearray, b: *Bytearray, slc: *Slice) callconv(.c) *Bytearray {
        return b.getslice(slc);
    }

    pub fn __reversed__(_: ?*SequenceD_bytearray, b: *Bytearray) callconv(.c) *Iterator {
        return b.reversed();
    }

    pub fn insert(_: ?*SequenceD_bytearray, b: *Bytearray, i: i64, val: *Int) callconv(.c) ?*NoneType {
        return b.insert(i, val.val);
    }

    pub fn append(_: ?*SequenceD_bytearray, b: *Bytearray, val: *Int) callconv(.c) ?*NoneType {
        return b.append(val.val);
    }

    pub fn reverse(_: ?*SequenceD_bytearray, b: *Bytearray) callconv(.c) ?*NoneType {
        return b.reverse();
    }
};

const SliceableD_SequenceD_bytearray = opaque {
    const Self = @This();
    pub const c_name = "struct B_SliceableD_SequenceD_bytearray";

    pub fn __getitem__(_: ?*Self, b: *Bytearray, i: *Int) callconv(.c) *Int {
        return boxedInt(b.getitem(i.val));
    }

    pub fn __getslice__(_: ?*Self, b: *Bytearray, slc: *Slice) callconv(.c) *Bytearray {
        return b.getslice(slc);
    }

    pub fn __setslice__(_: ?*Self, b: *Bytearray, wit: *Iterable, slc: *Slice, iterable: Word) callconv(.c) ?*NoneType {
        return b.setslice(wit, slc, iterable);
    }

    pub fn __delslice__(_: ?*Self, b: *Bytearray, slc: *Slice) callconv(.c) ?*NoneType {
        return b.delslice(slc);
    }
};

const IndexedD_SliceableD_SequenceD_bytearray = opaque {
    const Self = @This();
    pub const c_name = "struct B_IndexedD_SliceableD_SequenceD_bytearray";

    pub fn __getitem__(_: ?*Self, b: *Bytearray, i: *Int) callconv(.c) *Int {
        return boxedInt(b.getitem(i.val));
    }

    pub fn __setitem__(_: ?*Self, b: *Bytearray, i: *Int, val: *Int) callconv(.c) ?*NoneType {
        return b.setitem(i.val, val.val);
    }

    pub fn __delitem__(_: ?*Self, b: *Bytearray, i: *Int) callconv(.c) ?*NoneType {
        return b.delitem(i.val);
    }
};

const CollectionD_SequenceD_bytearray = opaque {
    const Self = @This();
    pub const c_name = "struct B_CollectionD_SequenceD_bytearray";

    pub fn __iter__(_: ?*Self, b: *Bytearray) callconv(.c) *Iterator {
        return b.iter();
    }

    pub fn __fromiter__(_: ?*Self, wit: ?*Iterable, iterable: Word) callconv(.c) *Bytearray {
        return Bytearray.fromiter(wit, iterable);
    }

    pub fn __len__(_: ?*Self, b: *Bytearray) callconv(.c) i64 {
        return b.nbytes;
    }
};

const TimesD_SequenceD_bytearray = opaque {
    const Self = @This();
    pub const c_name = "struct B_TimesD_SequenceD_bytearray";

    pub fn __add__(_: ?*Self, a: *Bytearray, b: *Bytearray) callconv(.c) *Bytearray {
        return a.add(b);
    }

    pub fn __zero__(_: ?*Self) callconv(.c) *Bytearray {
        return Bytearray.zero();
    }

    pub fn __mul__(_: ?*Self, b: *Bytearray, n: *Int) callconv(.c) *Bytearray {
        return b.mul(n.val);
    }

    pub fn __iadd__(_: ?*Self, a: *Bytearray, b: *Bytearray) callconv(.c) *Bytearray {
        return a.iadd(b);
    }

    pub fn __imul__(_: ?*Self, b: *Bytearray, n: *Int) callconv(.c) *Bytearray {
        return b.imul(n.val);
    }
};

// What C calls ////////////////////////////////////////////////////////////////

// The conversions of C strings for T, a str or bytes, and what C reads the
// bytes of a value with
fn Conversions(comptime T: type) type {
    return struct {
        fn borrow(text: [*:0]const u8) callconv(.c) *T {
            return T.borrow(std.mem.span(text));
        }

        fn copy(text: [*:0]const u8) callconv(.c) *T {
            return T.copy(std.mem.span(text));
        }

        fn borrowLen(text: [*]const c_char, n: i64) callconv(.c) *T {
            return T.borrow(textAt(text, n));
        }

        fn copyLen(text: [*]const c_char, n: i64) callconv(.c) *T {
            return T.copy(textAt(text, n));
        }

        fn textAt(text: [*]const c_char, n: i64) []const u8 {
            return @as([*]const u8, @ptrCast(text))[0..@intCast(n)];
        }

        fn copyTo(out: [*]u8, s: *T) callconv(.c) void {
            copyAll(s, out);
        }

        fn flattened(s: *T) callconv(.c) *T {
            return flatten(s);
        }

        // The bytes of s where they are, or for a node, a copy in malloc'd
        // memory, which copy_out gets for the caller to free
        fn read(s: *T, copy_out: *volatile ?[*]u8) callconv(.c) [*]const u8 {
            if (!isNode(s))
                return bytesOf(s);
            const res: [*]u8 = @ptrCast(c.malloc(sizeOf(s)) orelse common.raiseNoMemory());
            copy_out.* = res;
            copyAll(s, res);
            return res;
        }
    };
}

fn unfilledStr(nchars: i64, nbytes: i64) callconv(.c) *Str {
    checkLen(nbytes);
    return unfilled(Str, nchars, @intCast(nbytes));
}

fn unfilledBytes(nbytes: i64) callconv(.c) *Bytes {
    checkLen(nbytes);
    return unfilled(Bytes, 0, @intCast(nbytes));
}

// A walk of a str or bytes for C and Zig that take its bytes one leaf at a
// time (str.h). It lives on the stack only, which the collector scans.
pub const Chunks = extern struct {
    // Of a bytes if is_bytes, else of a str
    walk: Walk(Str, true),
    is_bytes: bool,

    pub const c_name = "struct act_chunks";
    pub const c_fields = .{ .walk = "" };

    fn ofStr(it: *Chunks, s: *Str) callconv(.c) void {
        it.is_bytes = false;
        it.walk.begin(s);
    }

    fn ofBytes(it: *Chunks, b: *Bytes) callconv(.c) void {
        it.is_bytes = true;
        it.bytesWalk().begin(b);
    }

    fn bytesWalk(it: *Chunks) *Walk(Bytes, true) {
        return @ptrCast(&it.walk);
    }

    // Whether there is another leaf, whose bytes are then in p and n
    fn next(it: *Chunks, p: *[*]const u8, n: *i64) callconv(.c) bool {
        const text = if (it.is_bytes)
            data(it.bytesWalk().next() orelse return false)
        else
            data(it.walk.next() orelse return false);
        p.* = text.ptr;
        n.* = @intCast(text.len);
        return true;
    }
};

pub const c_exports = .{
    .{ "ascii_char_strs", &ascii_chars },
    .{ "null_struct", &empty_str },
    .{ "null_bytes_struct", &empty_bytes },
    .{ "str_describe", &describe },

    .{ "B_strG_new", &Str.new },
    .{ "B_strD_", Str },
    .{ "B_strD_join_par", &Str.bracketed },
    .{ "B_str_from_str", &Str.fromStr },
    .{ "B_str_bool", &Str.bool },
    .{ "B_str_str", &Str.str },
    .{ "B_str_repr", &Str.repr },
    .{ "B_str_compare", &Str.compare },
    .{ "B_str_eq_leaves", &Str.eql },
    .{ "B_str_eq_lit_leaves", &Str.eqlText },
    .{ "B_str_hash", &Str.hash },
    .{ "B_str_add", &Str.add },
    .{ "B_str_concat", &Str.concat },
    .{ "B_str_zero", &Str.zero },
    .{ "B_str_mul", &Str.mul },
    .{ "B_str_getitem", &Str.getitem },
    .{ "B_str_getslice", &Str.getslice },
    .{ "B_str_contains", &Str.contains },
    .{ "B_str_fromiter", &Str.fromiter },
    .{ "B_str_iter", &Str.iter },
    .{ "B_str_iter_init", &IteratorD_str.initAt },
    .{ "B_IteratorD_strG_new", &IteratorD_str.new },
    .{ "B_IteratorD_strG_methods", &IteratorD_str.methods },
    .{ "B_ShowD_strD_", ShowD(Str) },
    .{ "B_BoolD_strD_", BoolD(Str) },
    .{ "B_OrdD_strD_", OrdD(Str) },
    .{ "B_HashableD_strD_", HashableD(Str) },
    .{ "B_TimesD_strD_", TimesD(Str) },
    .{ "B_ContainerD_strD_", ContainerD_str },
    .{ "B_ISliceableD_strD_", ISliceableD_str },
    .{ "actStrFromCString", &Conversions(Str).borrow },
    .{ "actStrFromCStringCopy", &Conversions(Str).copy },
    .{ "actStrFromCStringLength", &Conversions(Str).borrowLen },
    .{ "actStrFromCStringLengthCopy", &Conversions(Str).copyLen },
    .{ "actStrUnfilled", &unfilledStr },
    .{ "actStrToCString", &Str.toCString },
    .{ "actStrFlatten", &Conversions(Str).flattened },
    .{ "actStrCopyTo", &Conversions(Str).copyTo },
    .{ "actStrRead", &Conversions(Str).read },
    .{ "$byte_no", &Str.byteNo },
    .{ "$char_no", &Str.charNo },
    .{ "str_printed", &Str.printed },
    .{ "str_node", &Nodes(Str).node },

    .{ "B_bytesG_new", &Bytes.new },
    .{ "B_bytesD_", Bytes },
    .{ "B_bytes_bool", &Bytes.bool },
    .{ "B_bytes_str", &Bytes.str },
    .{ "B_bytes_repr", &Bytes.repr },
    .{ "B_bytes_eq", &Bytes.eql },
    .{ "B_bytes_lt", &Bytes.lt },
    .{ "B_bytes_hash", &Bytes.hash },
    .{ "B_bytes_add", &Bytes.add },
    .{ "B_bytes_concat", &Bytes.concat },
    .{ "B_bytes_zero", &Bytes.zero },
    .{ "B_bytes_mul", &Bytes.mul },
    .{ "B_bytes_getitem", &Bytes.getitem },
    .{ "B_bytes_getslice", &Bytes.getslice },
    .{ "B_bytes_contains", &Bytes.contains },
    .{ "B_bytes_iter", &Bytes.iter },
    .{ "B_bytes_iter_init", &IteratorD_bytes.initAt },
    .{ "B_IteratorD_bytesG_new", &IteratorD_bytes.new },
    .{ "B_IteratorD_bytesG_methods", &IteratorD_bytes.methods },
    .{ "B_ShowD_bytesD_", ShowD(Bytes) },
    .{ "B_BoolD_bytesD_", BoolD(Bytes) },
    .{ "B_OrdD_bytesD_", OrdD(Bytes) },
    .{ "B_HashableD_bytesD_", HashableD(Bytes) },
    .{ "B_TimesD_bytesD_", TimesD(Bytes) },
    .{ "B_ContainerD_bytesD_", ContainerD_bytes },
    .{ "B_ISliceableD_bytesD_", ISliceableD_bytes },
    .{ "actBytesFromCString", &Conversions(Bytes).borrow },
    .{ "actBytesFromCStringCopy", &Conversions(Bytes).copy },
    .{ "actBytesFromCStringLength", &Conversions(Bytes).borrowLen },
    .{ "actBytesFromCStringLengthCopy", &Conversions(Bytes).copyLen },
    .{ "actBytesUnfilled", &unfilledBytes },
    .{ "actBytesFlatten", &Conversions(Bytes).flattened },
    .{ "actBytesCopyTo", &Conversions(Bytes).copyTo },
    .{ "actBytesRead", &Conversions(Bytes).read },
    .{ "bytes_node", &Nodes(Bytes).node },

    .{ "actStrChunks", &Chunks.ofStr },
    .{ "actBytesChunks", &Chunks.ofBytes },
    .{ "actChunkNext", &Chunks.next },

    .{ "B_bytearrayG_new", &Bytearray.new },
    .{ "B_bytearrayD_", Bytearray },
    .{ "B_bytearray_bool", &Bytearray.bool },
    .{ "B_bytearray_str", &Bytearray.toStr },
    .{ "B_bytearray_repr", &Bytearray.repr },
    .{ "B_bytearray_eq", &Bytearray.eql },
    .{ "B_bytearray_lt", &Bytearray.lt },
    .{ "B_bytearray_add", &Bytearray.add },
    .{ "B_bytearray_zero", &Bytearray.zero },
    .{ "B_bytearray_mul", &Bytearray.mul },
    .{ "B_bytearray_iadd", &Bytearray.iadd },
    .{ "B_bytearray_imul", &Bytearray.imul },
    .{ "B_bytearray_getitem", &Bytearray.getitem },
    .{ "B_bytearray_setitem", &Bytearray.setitem },
    .{ "B_bytearray_delitem", &Bytearray.delitem },
    .{ "B_bytearray_getslice", &Bytearray.getslice },
    .{ "B_bytearray_setslice", &Bytearray.setslice },
    .{ "B_bytearray_delslice", &Bytearray.delslice },
    .{ "B_bytearray_insert", &Bytearray.insert },
    .{ "B_bytearray_append", &Bytearray.append },
    .{ "B_bytearray_reverse", &Bytearray.reverse },
    .{ "B_bytearray_reversed", &Bytearray.reversed },
    .{ "B_bytearray_contains", &Bytearray.contains },
    .{ "B_bytearray_fromiter", &Bytearray.fromiter },
    .{ "B_bytearray_iter", &Bytearray.iter },
    .{ "B_bytearray_iter_init", &IteratorD_bytearray.initAt },
    .{ "B_IteratorD_bytearrayG_new", &IteratorD_bytearray.new },
    .{ "B_IteratorD_bytearrayG_methods", &IteratorD_bytearray.methods },
    .{ "B_ShowD_bytearrayD_", ShowD(Bytearray) },
    .{ "B_BoolD_bytearrayD_", BoolD(Bytearray) },
    .{ "B_OrdD_bytearrayD_", OrdD(Bytearray) },
    .{ "B_ContainerD_bytearrayD_", ContainerD_bytearray },
    .{ "B_SequenceD_bytearrayD_", SequenceD_bytearray },
    .{ "B_SliceableD_SequenceD_bytearrayD_", SliceableD_SequenceD_bytearray },
    .{ "B_IndexedD_SliceableD_SequenceD_bytearrayD_", IndexedD_SliceableD_SequenceD_bytearray },
    .{ "B_CollectionD_SequenceD_bytearrayD_", CollectionD_SequenceD_bytearray },
    .{ "B_TimesD_SequenceD_bytearrayD_", TimesD_SequenceD_bytearray },
};

comptime {
    common.exportAll(@This());
}
