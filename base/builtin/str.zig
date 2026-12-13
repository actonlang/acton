// str methods written in Zig, so that the vector loops of str_simd.zig are
// inlined into them. The structs and functions of the C runtime that they use
// are declared here. New str and tuple objects come from functions of str.c,
// which allocate them as the rest of the runtime does.
//
// A raise longjmps out of the Zig frames that called it. Zig knows nothing of
// that, so no defer or errdefer may wait in a function that can raise.

const std = @import("std");
const simd = @import("str_simd.zig");

const Class = opaque {};
const Exception = opaque {};
const Tuple = opaque {};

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

// struct B_int in int.h
const Int = extern struct {
    class: *Class,
    val: i64,
};

// MAX_STR_LEN in str.h
const max_str_len: i64 = std.math.maxInt(i64) / 8;

// The one-char strs of the ASCII chars, and the empty str
extern var ascii_char_strs: [128]Str;
extern var null_struct: Str;

extern var B_str_too_long_error: Exception;
extern var B_ShowD_strG_witness: *anyopaque;

extern fn @"$RAISE"(e: *Exception) noreturn;
extern fn actStrUnfilled(nchars: i64, nbytes: i64) *Str;
extern fn str_tuple3(a: *anyopaque, b: *anyopaque, c: *anyopaque) *Tuple;
extern fn normalize_slice(slc: *Slice, len: i64, slen: *i64, start: *i64, stop: *i64, step: *i64) void;
extern fn str_raise_index_error(i: i64) noreturn;
extern fn str_raise_key_error(show: *anyopaque, key: *anyopaque, message: [*:0]const u8) noreturn;
extern fn memchr(p: [*]const u8, c: c_int, n: usize) ?[*]const u8;

// The bytes of s
inline fn data(s: *const Str) []u8 {
    return s.str[0..@intCast(s.nbytes)];
}

// A new str of nchars chars in nbytes bytes, which the caller fills in
inline fn newStr(nchars: i64, nbytes: usize) *Str {
    return actStrUnfilled(nchars, @intCast(nbytes));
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

// The number of chars in s from offset b to offset e, both offsets of chars
// in s or its length
inline fn charsBetween(s: *const Str, b: usize, e: usize) i64 {
    if (s.nchars == s.nbytes)
        return @intCast(e - b);
    return @intCast(simd.charStarts(s.str + b, e - b));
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

// The part of s that find, count and the other search methods search, in
// chars. As for slices, a negative index counts from the end, and an index
// outside s is clamped to it. Omitted arguments come as 0 and the largest
// int64. null if start is beyond the end of s. end can be before start.
const Range = struct { start: i64, end: i64 };

inline fn searchRange(s: *const Str, start: i64, end: i64) ?Range {
    const n = s.nchars;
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
inline fn byteRange(s: *const Str, r: Range) [2]usize {
    const b = skipChars(s, 0, r.start);
    const e = if (r.end == s.nchars) data(s).len else skipChars(s, b, r.end - r.start);
    return .{ b, e };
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

// The number of occurrences of pat in text that do not overlap. The empty
// pattern occurs before every byte and at the end of text.
fn count(text: []const u8, pat: []const u8) usize {
    if (pat.len > text.len)
        return 0;
    if (pat.len == 0)
        return text.len + 1;
    if (pat.len == 1)
        return simd.countByte(text.ptr, text.len, pat[0]);
    var b: Bmh = undefined;
    b.init(pat);
    var n: usize = 0;
    var t = text;
    while (b.search(t)) |i| {
        n += 1;
        t = t[i + pat.len ..];
    }
    return n;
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

export fn B_str_contains(s: *Str, sub: *Str) callconv(.c) bool {
    return search(data(s), data(sub)) != null;
}

inline fn find(s: *Str, sub: *Str, start: i64, end: i64) i64 {
    const r = searchRange(s, start, end) orelse return -1;
    if (r.end < r.start)
        return -1;
    const b, const e = byteRange(s, r);
    const n = search(s.str[b..e], data(sub)) orelse return -1;
    return r.start + charsBetween(s, b, b + n);
}

inline fn rfind(s: *Str, sub: *Str, start: i64, end: i64) i64 {
    const r = searchRange(s, start, end) orelse return -1;
    if (r.end < r.start)
        return -1;
    const b, const e = byteRange(s, r);
    const n = rsearch(s.str[b..e], data(sub)) orelse return -1;
    return r.start + charsBetween(s, b, b + n);
}

export fn B_strD_find(s: *Str, sub: *Str, start: i64, end: i64) callconv(.c) i64 {
    return find(s, sub, start, end);
}

export fn B_strD_rfind(s: *Str, sub: *Str, start: i64, end: i64) callconv(.c) i64 {
    return rfind(s, sub, start, end);
}

export fn B_strD_index(s: *Str, sub: *Str, start: i64, end: i64) callconv(.c) i64 {
    const n = find(s, sub, start, end);
    if (n < 0)
        str_raise_key_error(B_ShowD_strG_witness, sub, "index: substring not found");
    return n;
}

export fn B_strD_rindex(s: *Str, sub: *Str, start: i64, end: i64) callconv(.c) i64 {
    const n = rfind(s, sub, start, end);
    if (n < 0)
        str_raise_key_error(B_ShowD_strG_witness, sub, "rindex: substring not found");
    return n;
}

export fn B_strD_count(s: *Str, sub: *Str, start: i64, end: i64) callconv(.c) i64 {
    const r = searchRange(s, start, end) orelse return 0;
    if (sub.nbytes == 0) {
        // The empty str occurs before every char and at the end
        const n = r.end - r.start;
        return if (n < 0) 0 else n + 1;
    }
    if (r.end <= r.start)
        return 0;
    const b, const e = byteRange(s, r);
    return @intCast(count(s.str[b..e], data(sub)));
}

export fn B_strD_startswith(s: *Str, sub: *Str, start: i64, end: i64) callconv(.c) bool {
    const r = searchRange(s, start, end) orelse return false;
    if (r.end - r.start < sub.nchars)
        return false;
    const b = skipChars(s, 0, r.start);
    const n = data(sub).len;
    if (data(s).len - b < n)
        return false;
    return std.mem.eql(u8, s.str[b..][0..n], data(sub));
}

export fn B_strD_endswith(s: *Str, sub: *Str, start: i64, end: i64) callconv(.c) bool {
    const r = searchRange(s, start, end) orelse return false;
    if (r.end - r.start < sub.nchars)
        return false;
    const e = skipChars(s, data(s).len, r.end - s.nchars);
    const n = data(sub).len;
    if (e < n)
        return false;
    return std.mem.eql(u8, s.str[e - n .. e], data(sub));
}

// The chars of s before the sep at offset b, sep and the chars after it
fn split3(s: *Str, sep: *Str, b: usize) *Tuple {
    const n = charsBetween(s, 0, b);
    const left = newStr(n, b);
    @memcpy(left.str[0..b], s.str[0..b]);
    const e = b + data(sep).len;
    const rest = data(s).len - e;
    const right = newStr(s.nchars - n - sep.nchars, rest);
    @memcpy(right.str[0..rest], s.str[e..][0..rest]);
    return str_tuple3(left, sep, right);
}

export fn B_strD_partition(s: *Str, sep: *Str) callconv(.c) *Tuple {
    const b = search(data(s), data(sep)) orelse return str_tuple3(s, &null_struct, &null_struct);
    return split3(s, sep, b);
}

export fn B_strD_rpartition(s: *Str, sep: *Str) callconv(.c) *Tuple {
    const b = rsearch(data(s), data(sep)) orelse return str_tuple3(&null_struct, &null_struct, s);
    return split3(s, sep, b);
}

export fn B_strD_replace(s: *Str, old: *Str, new: *Str, count_arg: ?*Int) callconv(.c) *Str {
    // A negative count, like no count, replaces every occurrence
    var limit: i64 = if (count_arg) |c| c.val else std.math.maxInt(i64);
    if (limit < 0)
        limit = std.math.maxInt(i64);
    if (limit == 0)
        return s;
    const found: i64 = if (old.nbytes == 0) s.nchars + 1 else @intCast(count(data(s), data(old)));
    const c = @min(limit, found);
    if (c == 0)
        return s;
    // The result can be far longer than the input. The count times the
    // growth of each replacement could overflow, so the count is checked
    // against how many replacements fit instead.
    const growth = new.nbytes - old.nbytes;
    if (growth > 0 and c > @divTrunc(max_str_len - s.nbytes, growth))
        @"$RAISE"(&B_str_too_long_error);
    const res = newStr(s.nchars + c * (new.nchars - old.nchars), @intCast(s.nbytes + c * growth));
    const src = data(s);
    const out = data(res);
    var pat: Bmh = undefined;
    pat.init(data(old));
    var p: usize = 0;
    var q: usize = 0;
    for (0..@intCast(c)) |i| {
        // An empty old str occurs before every char: step over one char,
        // not one byte
        const n = if (i > 0 and old.nbytes == 0) byteLength(src[p]) else pat.search(src[p..]).?;
        @memcpy(out[q..][0..n], src[p..][0..n]);
        p += n;
        q += n;
        @memcpy(out[q..][0..data(new).len], data(new));
        p += data(old).len;
        q += data(new).len;
    }
    @memcpy(out[q..], src[p..]);
    return res;
}
