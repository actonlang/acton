// str methods written in Zig, so that the vector loops of str_simd.zig are
// inlined into them. The structs and functions of the C runtime that they use
// are declared here.
//
// A raise longjmps out of the Zig frames that called it. Zig knows nothing of
// that, so no defer or errdefer may wait in a function that can raise.

const simd = @import("str_simd.zig");

const Class = opaque {};

// struct B_str in str.h
const Str = extern struct {
    class: *Class,
    nbytes: i64,
    nchars: i64,
    // nbytes bytes of UTF-8
    str: [*]u8,
};

// struct B_slice in slice.h
const Slice = extern struct {
    class: *anyopaque,
    start: ?*i64,
    stop: ?*i64,
    step: ?*i64,
};

extern var B_strG_methods: Class;
// The one-char strs of the ASCII chars, and the empty str
extern var ascii_char_strs: [128]Str;
extern var null_struct: Str;

extern fn acton_malloc(size: usize) ?*anyopaque;
extern fn acton_malloc_atomic(size: usize) ?*anyopaque;
extern fn normalize_slice(slc: *Slice, len: i64, slen: *i64, start: *i64, stop: *i64, step: *i64) void;
extern fn str_raise_index_error(i: i64) noreturn;
extern fn str_raise_allocation_failed() noreturn;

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

// A new str of nchars chars in nbytes bytes, which the caller fills in. As in
// NEW_UNFILLED_STR in str.c, the data is pointer-free and ends with a NUL.
fn newStr(nchars: i64, nbytes: usize) *Str {
    const res: *Str = @ptrCast(@alignCast(acton_malloc(@sizeOf(Str)) orelse str_raise_allocation_failed()));
    const data: [*]u8 = @ptrCast(acton_malloc_atomic(nbytes + 1) orelse str_raise_allocation_failed());
    data[nbytes] = 0;
    res.* = .{ .class = &B_strG_methods, .nbytes = @intCast(nbytes), .nchars = nchars, .str = data };
    return res;
}

// The offset in s of the char n chars after the char at offset b, or before
// it if n is negative. b is the offset of a char in s or the length of s, and
// so is the result.
inline fn skipChars(s: *const Str, b: usize, n: i64) usize {
    if (s.nchars == s.nbytes) // ASCII str
        return @intCast(@as(i64, @intCast(b)) + n);
    const p = s.str;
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
    return i + simd.skipChars(p + i, @as(usize, @intCast(s.nbytes)) - i, @intCast(n));
}

// The str of the char at offset b in s
inline fn charAt(s: *const Str, b: usize) *Str {
    const c = s.str[b];
    if (c < 0x80)
        return &ascii_char_strs[c];
    const n = byteLength(c);
    const res = newStr(1, n);
    @memcpy(res.str[0..n], s.str[b..][0..n]);
    return res;
}

export fn B_str_getitem(s: *Str, i: i64) callconv(.c) *Str {
    // A negative index counts from the end
    const ix = if (i < 0) i + s.nchars else i;
    if (ix < 0 or ix >= s.nchars)
        str_raise_index_error(i);
    return charAt(s, skipChars(s, 0, ix));
}

export fn B_str_getslice(s: *Str, slc: *Slice) callconv(.c) *Str {
    var slen: i64 = undefined;
    var start: i64 = undefined;
    var stop: i64 = undefined;
    var step: i64 = undefined;
    normalize_slice(slc, s.nchars, &slen, &start, &stop, &step);
    if (slen == 0)
        return &null_struct;
    const p = s.str;
    var t = skipChars(s, 0, start);
    if (step == 1) {
        // A contiguous run of chars, copied in one go
        const e = skipChars(s, t, slen);
        const res = newStr(slen, e - t);
        @memcpy(res.str[0 .. e - t], p[t..e]);
        return res;
    }
    // The first pass computes the length of the result in bytes and the
    // second one copies the chars. Neither steps beyond the last char of the
    // slice.
    const n: usize = @intCast(slen);
    var nbytes: usize = 0;
    var u = t;
    for (0..n) |j| {
        nbytes += byteLength(p[u]);
        if (j < n - 1)
            u = skipChars(s, u, step);
    }
    const res = newStr(slen, nbytes);
    var q: usize = 0;
    for (0..n) |j| {
        const len = byteLength(p[t]);
        @memcpy(res.str[q..][0..len], p[t..][0..len]);
        q += len;
        if (j < n - 1)
            t = skipChars(s, t, step);
    }
    return res;
}
