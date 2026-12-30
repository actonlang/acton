// str, bytes and bytearray methods written in Zig, so that the vector loops of
// str_simd.zig are inlined into them. The structs and functions of the C
// runtime that they use are declared here. unfilled and tuple3 allocate new
// objects as the macros of str.c and tuple.h do.
//
// A raise longjmps out of the Zig frames that called it. Zig knows nothing of
// that, so no defer or errdefer may wait in a function that can raise.

const std = @import("std");
const builtin = @import("builtin");
const simd = @import("str_simd.zig");
const common = @import("common.zig");
const Slice = @import("slice.zig").Slice;
const Bool = @import("bool.zig").Bool;

const Class = common.Class;
const Exception = common.Exception;
const List = common.List;
const Tuple = common.Tuple;
const Int = common.Int;

// struct B_str in str.h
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

    // What generated code calls for a str without a witness

    const getslice = shared.getslice;
    const mul = shared.mul;

    fn getitem(s: *Str, i: i64) callconv(.c) *Str {
        // A negative index counts from the end
        const ix = if (i < 0) i + s.nchars else i;
        if (ix < 0 or ix >= s.nchars)
            str_raise_index_error(i);
        if (isNode(s)) {
            const leaf, _, const c = leafOfChar(s, ix);
            return charAt(leaf, charOffset(leaf, ix - c));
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

// struct B_bytes in str.h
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

    // What generated code calls for a bytes without a witness
    const getslice = shared.getslice;
    const mul = shared.mul;
};

// struct B_strN in str.h: a node, which holds two strs, its children, in
// place of bytes
const StrN = extern struct {
    class: *Class,
    nbytes: i64,
    nchars: i64,
    bytes: ?[*]u8,
    left: *Str,
    right: *Str,
    depth: i64,
};

// struct B_bytesN in str.h
const BytesN = extern struct {
    class: *Class,
    nbytes: i64,
    bytes: ?[*]u8,
    left: *Bytes,
    right: *Bytes,
    depth: i64,
};

// A node's left lies where a view's base does, and its right in the word
// past a view's struct, as the descriptors of str and bytes name them
// (str_describe in str.c)
comptime {
    std.debug.assert(@offsetOf(StrN, "bytes") == @offsetOf(Str, "bytes"));
    std.debug.assert(@offsetOf(BytesN, "bytes") == @offsetOf(Bytes, "bytes"));
    std.debug.assert(@offsetOf(StrN, "left") == @offsetOf(Str, "base"));
    std.debug.assert(@offsetOf(BytesN, "left") == @offsetOf(Bytes, "base"));
    std.debug.assert(@offsetOf(StrN, "right") == @sizeOf(Str));
    std.debug.assert(@offsetOf(BytesN, "right") == @sizeOf(Bytes));
}

// struct B_bytearray in str.h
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

    // What generated code calls for a bytearray without a witness
    const getslice = shared.getslice;
    const mul = shared.mul;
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
extern fn str_node(left: *Str, right: *Str) *Str;
extern fn bytes_node(left: *Bytes, right: *Bytes) *Bytes;
extern fn str_join(sep: *Str, n: i64, parts: [*]const *Str) *Str;
extern fn bytes_join(sep: *Bytes, n: i64, parts: [*]const *Bytes) *Bytes;
extern fn str_repeat(s: *Str, n: i64) *Str;
extern fn bytes_repeat(s: *Bytes, n: i64) *Bytes;
extern fn actStrFlatten(s: *Str) *Str;
extern fn actBytesFlatten(b: *Bytes) *Bytes;
extern fn utf8proc_get_property(cp: i32) *const Utf8procProperty;
extern fn utf8proc_toupper(cp: i32) i32;
extern fn utf8proc_tolower(cp: i32) i32;
extern fn utf8proc_totitle(cp: i32) i32;

// The bytes of s, a str, bytes or bytearray, which is flat: a node's bytes
// field is null
inline fn bytesOf(s: anytype) [*]u8 {
    return if (@TypeOf(s.*) == Bytearray) s.str else @constCast(s.bytes.?);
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
// hold nchars chars. Its base is s's block, so views never chain. It is one
// word longer than T, so that the word under a node's right, which the
// descriptor of its class names, is its own and zero.
inline fn viewOf(s: anytype, b: usize, e: usize, nchars: i64) @TypeOf(s) {
    const T = @TypeOf(s.*);
    const methods: *const Class = if (T == Str) &B_strG_methods else &B_bytesG_methods;
    const res: *T = @ptrCast(@alignCast(str_new_view(methods, @sizeOf(T) + @sizeOf(usize))));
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
// bytearray as its data and a header in the kind of its struct. Class is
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
            const res = common.cleared(T, common.kindOf(T), &B_bytearrayG_methods);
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

// A new tuple of a, b and c, made as $NEWTUPLE in tuple.h makes it with
// acton_new and GC_I_NORMAL: from acton_malloc, with class stored before any
// other field. Keep the two in step
inline fn tuple3(a: *anyopaque, b: *anyopaque, c: *anyopaque) *Tuple {
    const t: *Tuple = @ptrCast(@alignCast(acton_malloc(@sizeOf(Tuple) + 3 * @sizeOf(*anyopaque)).?));
    t.class = &B_tupleG_methods;
    t.size = 3;
    const components = t.components();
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
// most this many bytes is one flat copy: STR_COPY_LIMIT in str.c
const copy_limit = 1024;

// The entries of a walk stack, more than any node is deep, as the C cursor
// act_chunks in str.h has them
const walk_depth = 96;

// Whether s, a str, bytes or bytearray, is a node. A bytearray never is.
inline fn isNode(s: anytype) bool {
    return @TypeOf(s.*) != Bytearray and s.bytes == null;
}

// The node struct of T, a str or bytes
fn Node(comptime T: type) type {
    return if (T == Str) StrN else BytesN;
}

// s, a node, as its node struct
inline fn nodeOf(s: anytype) *Node(@TypeOf(s.*)) {
    return @ptrCast(@alignCast(s));
}

// The number of bytes of s, a str, bytes or bytearray, a node too
inline fn sizeOf(s: anytype) usize {
    return @intCast(s.nbytes);
}

// s itself when it is flat, else a new flat value of its bytes, which the
// methods that build new bytes read in place of a node
inline fn flat(s: anytype) @TypeOf(s) {
    return switch (@TypeOf(s.*)) {
        Str => if (s.bytes != null) s else actStrFlatten(s),
        Bytes => if (s.bytes != null) s else actBytesFlatten(s),
        else => s,
    };
}

// A walk of a value of walk_ahead_bytes or more finds leaves up to
// walk_find ahead of the one it hands out, each prefetched, and prefetches
// the bytes of the leaf walk_load ahead into the second level cache. A walk
// of a smaller value hands out one leaf at a time with no prefetch. A walk
// where the leaf walk_load ahead has been the one before it walk_same times
// in a row stops finding leaves ahead, and goes on one leaf at a time once
// it has handed out those it found. All as the C cursor act_chunks does,
// with ACT_CHUNKS_AHEAD_BYTES in str.h and CHUNKS_FIND, CHUNKS_LOAD and
// CHUNKS_SAME in str.c, where a note says what the numbers were measured
// on and what they follow.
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
// processors and 64 on most others, as CHUNKS_LINE in str.c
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
fn Walk(comptime T: type, comptime forward: bool) type {
    return struct {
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

        // The leaf of s that holds byte b, b < s.nbytes, and the offset of
        // its first byte in s. The subtrees after it are left on the stack,
        // or those before it in a walk back. A walk is declared undefined,
        // and start sets each field that it reads before it writes it.
        // Clearing the stack and the leaves found costs about a kilobyte of
        // stores, so only a walk that is on the stack during an allocation
        // is cleared, by clear.
        fn start(self: *Self, s: *T, b: usize) struct { *T, usize } {
            self.sp = 0;
            self.asp = 0;
            self.head = 0;
            self.count = 0;
            self.want = 0;
            self.loaded = null;
            self.same = 0;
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
        fn next(self: *Self) ?*T {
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

// The leaf of s, a node, that holds char i, 0 <= i <= length(s), the last
// leaf for i = length(s), with the offsets in s of its first byte and its
// first char: a descent by the lengths of the children in chars
fn leafOfChar(s: anytype, i: i64) struct { @TypeOf(s), usize, i64 } {
    var x = s;
    var b: usize = 0;
    var c: i64 = 0;
    while (isNode(x)) {
        const n = nodeOf(x);
        if (i - c < length(n.left)) {
            x = n.left;
        } else {
            c += length(n.left);
            b += sizeOf(n.left);
            x = n.right;
        }
    }
    return .{ x, b, c };
}

// The offset in s, a node, of char i, 0 <= i <= length(s)
fn nodeCharOffset(s: anytype, i: i64) usize {
    if (oneByteChars(s))
        return @intCast(i);
    const leaf, const b, const c = leafOfChar(s, i);
    return b + charOffset(leaf, i - c);
}

// The number of chars in s, a node, before offset b, the offset of a char in
// s or its length
fn nodeCharIndex(s: anytype, b: usize) i64 {
    if (oneByteChars(s))
        return @intCast(b);
    var x = s;
    var off: usize = 0;
    var c: i64 = 0;
    while (isNode(x)) {
        const n = nodeOf(x);
        const ln = sizeOf(n.left);
        if (b - off < ln) {
            x = n.left;
        } else {
            off += ln;
            c += length(n.left);
            x = n.right;
        }
    }
    return c + charIndex(x, b - off);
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

// a and then b, pieces of a slice of a node: a node over them, or one flat
// copy when they hold at most the copy limit together, and so are flat
fn catPieces(a: anytype, b: @TypeOf(a)) @TypeOf(a) {
    const T = @TypeOf(a.*);
    const n = sizeOf(a) + sizeOf(b);
    if (n > copy_limit)
        return if (T == Str) str_node(a, b) else bytes_node(a, b);
    const res = unfilled(T, length(a) + length(b), n);
    @memcpy(bytesOf(res)[0..data(a).len], data(a));
    @memcpy(bytesOf(res)[data(a).len..n], data(b));
    return res;
}

// The chars of x from offset b to offset e, both offsets of chars in x or
// its length, b < e: x itself when they are all of it, a slice of a leaf, or
// the pieces of its two children joined by catPieces. The new nodes are no
// deeper than x.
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
    return catPieces(sliceTree(n.left, b, ln), sliceTree(n.right, 0, e - ln));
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
// compiled for each of the types T, which names each of them as its own
fn Shared(comptime T: type) type {
    return struct {
        const kind: simd.Kind = if (T == Str) .str else .bytes;

        // Whether a value of T can be a node: a bytearray never is
        const nodes = T != Bytearray;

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
            const c = if (old.nbytes == 1)
                @min(limit, @as(i64, @intCast(nodeMatches(s, old, 0, sizeOf(s)))))
            else
                leafMatches(false, s, &pat, limit, "", undefined);
            if (c == 0)
                return s;
            const growth = new.nbytes - old.nbytes;
            if (growth > 0 and c > @divTrunc(max_str_len - s.nbytes, growth))
                @"$RAISE"(&B_str_too_long_error);
            const nchars = length(s) + c * (length(new) - length(old));
            const res = unfilled(T, nchars, @intCast(s.nbytes + c * growth));
            _ = leafMatches(true, s, &pat, c, data(flat(new)), bytesOf(res));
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
                    _ = B_list_base_append(res, slicePart(s, i, len));
                    break;
                }
                const b = i;
                while (i < len) {
                    const n = if (one_byte) 1 else byteLength(p[i]);
                    if (isSpace(kind, p + i, n))
                        break;
                    i += n;
                }
                _ = B_list_base_append(res, slicePart(s, b, i));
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
                            _ = B_list_base_append(res, nodeSlice(s, b, off + i, null));
                            words += 1;
                            word = null;
                        }
                    } else if (!space) {
                        if (words == maxs) {
                            _ = B_list_base_append(res, nodeSlice(s, off + i, len, null));
                            return res;
                        }
                        word = off + i;
                    }
                    i += k;
                }
                off += n;
            }
            if (word) |b|
                _ = B_list_base_append(res, nodeSlice(s, b, len, null));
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
                _ = B_list_base_append(self.res, nodeSlice(self.s, self.b, p, null));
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
            _ = B_list_base_append(res, nodeSlice(s, sp.b, sizeOf(s), null));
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
                @"$RAISE"(errors.separator);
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
                _ = B_list_base_append(res, piece);
            for (0..more) |_| {
                const k = pat.search(text[b..]).?;
                _ = B_list_base_append(res, slicePart(s, b, b + k));
                b += k + seplen;
            }
            _ = B_list_base_append(res, slicePart(s, b, text.len));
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
                    _ = B_list_base_append(res, nodeSlice(s, b, off + k + if (keep) brk else 0, null));
                    b = off + k + brk;
                    i = k + brk;
                }
                i = if (i > n) i - n else 0;
                off += n;
            }
            if (b < sizeOf(s))
                _ = B_list_base_append(res, nodeSlice(s, b, sizeOf(s), null));
            return res;
        }

        pub fn splitlines(s: *T, keepends: ?*Bool) callconv(.c) *List {
            const keep = if (keepends) |k| k.val else false;
            if (nodes and isNode(s))
                return nodeSplitlines(s, keep);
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
                    _ = B_list_base_append(res, slicePart(s, b, i));
                    break;
                }
                // The line breaks are ASCII, one byte each. \r\n ends a line
                // as one.
                const brk: usize = if (text[i] == '\r' and i + 1 < text.len and text[i + 1] == '\n') 2 else 1;
                _ = B_list_base_append(res, slicePart(s, b, if (keep) i + brk else i));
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
            // A str or bytes is one concatenation of the parts and the
            // separators, with nodes past the copy limit
            if (nodes)
                return if (T == Str) str_join(s, @intCast(n), parts.ptr) else bytes_join(s, @intCast(n), parts.ptr);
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

        // The number of bytes of the char that starts with byte c
        inline fn charLength(c: u8) usize {
            return if (T == Str) byteLength(c) else 1;
        }

        inline fn stripSet(cs: ?*T) CharSet {
            return if (cs) |c| CharSet.init(flat(c)) else whitespace;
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
            const f = fillChar(fill, &B_str_invalid_rjust_fill_error);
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
            const c = if (k == 0) p[0] else mapAscii(first, p[0]);
            if (T != Bytearray and c == p[0] and !simd.hasLetter(p + k, len - k, lo))
                return s;
            const res = unfilled(T, length(s), len);
            bytesOf(res)[0] = c;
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
                const c = caseOf(bytesOf(s) + i, n);
                if (c == bad)
                    return false;
                if (c != .none)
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

        // What generated code calls for a slice or a product

        pub fn getslice(s: *T, slc: *Slice) callconv(.c) *T {
            var slen: i64 = undefined;
            var start: i64 = undefined;
            var stop: i64 = undefined;
            var step: i64 = undefined;
            normalize_slice(slc, length(s), &slen, &start, &stop, &step);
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
            const len = sizeOf(s);
            const nbytes = len * @as(usize, @intCast(n));
            // Past twice the copy limit, a str or bytes is a tree of nodes
            // over one shared unit, so s is flat below it
            if (T != Bytearray and nbytes > 2 * copy_limit)
                return if (T == Str) str_repeat(s, n) else bytes_repeat(s, n);
            const res = unfilled(T, length(s) * n, nbytes);
            const out = data(res);
            if (len == 1) {
                setBytes(out, bytesOf(s)[0]);
                return res;
            }
            // One copy, then the copies so far copied again, which doubles
            // them until the rest takes fewer
            copyAll(s, out.ptr);
            var done = len;
            while (done < nbytes) {
                const k = @min(done, nbytes - done);
                @memcpy(out[done..][0..k], out[0..k]);
                done += k;
            }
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
                return &null_struct;
            if (text.len > max_str_len / 2)
                @"$RAISE"(&B_str_too_long_error);
            const n = 2 * text.len;
            const res = unfilled(Str, @intCast(n), n);
            simd.hexEncode(bytesOf(res), text.ptr, text.len);
            return res;
        }

        pub fn from_hex(s: *Str) callconv(.c) *T {
            const text = data(flat(s));
            if (text.len % 2 != 0)
                @"$RAISE"(&B_str_odd_hex_length_error);
            if (text.len == 0)
                return empty(T);
            const n = text.len / 2;
            const res = unfilled(T, @intCast(n), n);
            if (!simd.hexDecode(bytesOf(res), text.ptr, n))
                @"$RAISE"(&B_str_invalid_hex_error);
            return res;
        }
    };
}

// What this file exports
pub const c_exports = .{
    .{ "B_strD_", Str },
    .{ "B_str_getslice", &Str.getslice },
    .{ "B_str_mul", &Str.mul },
    .{ "B_str_getitem", &Str.getitem },
    .{ "B_str_contains", &Str.contains },
    .{ "B_bytesD_", Bytes },
    .{ "B_bytes_getslice", &Bytes.getslice },
    .{ "B_bytes_mul", &Bytes.mul },
    .{ "B_bytearrayD_", Bytearray },
    .{ "B_bytearray_getslice", &Bytearray.getslice },
    .{ "B_bytearray_mul", &Bytearray.mul },
};

comptime {
    common.exportAll(@This());
}
