// Vector loops for the str, bytes and bytearray methods in str.zig.
// Each takes a pointer and a length. The vectors are 16 bytes, the width of
// NEON and of the SSE in x86_64_v2, which the default targets of every
// platform have, and some loops take 8 to 15 bytes as two vectors of 8.
//
// The helpers are inline, as a Debug build, which compiles this file without
// optimization, would otherwise call them for every block.

const common = @import("common.zig");

const V = @Vector(16, u8);
const VI = @Vector(16, i8);

/// Which line breaks and ASCII white space a text has: those of a str, or the
/// fewer ones of bytes and bytearray
pub const Kind = enum { str, bytes };

inline fn load(p: [*]const u8, i: usize) V {
    return p[i..][0..16].*;
}

inline fn splat(c: u8) V {
    return @splat(c);
}

// A vector of n lanes that are all c
inline fn splatN(comptime n: usize, c: u8) @Vector(n, u8) {
    return @splat(c);
}

// 0xff in the lanes where b is true and 0 in the others
inline fn mask(b: @Vector(16, bool)) V {
    return @select(u8, b, splat(0xff), splat(0));
}

inline fn sum(v: V) u64 {
    return @reduce(.Add, @as(@Vector(16, u16), v));
}

// The number of bytes b in p[0..len) where b & m is c
inline fn countMasked(p: [*]const u8, len: usize, m: u8, c: u8) u64 {
    const vm = splat(m);
    const vc = splat(c);
    var total: u64 = 0;
    var i: usize = 0;
    // A lane counts a match by subtracting 0xff, which adds 1. It gains at
    // most 1 per round, so it counts 255 rounds before it can wrap.
    while (len - i >= 64) {
        const rounds = @min((len - i) / 64, 255);
        var a0 = splat(0);
        var a1 = splat(0);
        var a2 = splat(0);
        var a3 = splat(0);
        for (0..rounds) |_| {
            a0 -%= mask((load(p, i) & vm) == vc);
            a1 -%= mask((load(p, i + 16) & vm) == vc);
            a2 -%= mask((load(p, i + 32) & vm) == vc);
            a3 -%= mask((load(p, i + 48) & vm) == vc);
            i += 64;
        }
        total += sum(a0) + sum(a1) + sum(a2) + sum(a3);
    }
    var a = splat(0);
    while (len - i >= 16) : (i += 16) {
        a -%= mask((load(p, i) & vm) == vc);
    }
    total += sum(a);
    while (i < len) : (i += 1) {
        total += @intFromBool((p[i] & m) == c);
    }
    return total;
}

/// Whether every byte in p[0..len) is ASCII
pub inline fn isAscii(p: [*]const u8, len: usize) bool {
    var i: usize = 0;
    while (len - i >= 16) : (i += 16) {
        if (@reduce(.Or, load(p, i) >= splat(0x80)))
            return false;
    }
    while (i < len) : (i += 1) {
        if (p[i] >= 0x80)
            return false;
    }
    return true;
}

/// The number of bytes in p[0..len) that are c
pub inline fn countByte(p: [*]const u8, len: usize, c: u8) u64 {
    return countMasked(p, len, 0xff, c);
}

// The lanes of cur moved k lanes up, with the last k lanes of prev below them
inline fn before(prev: V, cur: V, comptime k: i32) V {
    const m = comptime blk: {
        var a: [16]i32 = undefined;
        for (0..16) |j| {
            const src: i32 = @as(i32, @intCast(j)) - k;
            // A negative element ~x selects lane x of the second vector
            a[j] = if (src < 0) 16 + src else ~src;
        }
        break :blk a;
    };
    return @shuffle(u8, prev, cur, m);
}

// The lanes of v that are line breaks, as isLineBreak has them
inline fn lineBreaks(v: V, comptime k: Kind) @Vector(16, bool) {
    return switch (k) {
        .str => ((v -% splat(0x0a)) < splat(4)) | ((v -% splat(0x1c)) < splat(3)),
        .bytes => (v == splat('\n')) | (v == splat('\r')),
    };
}

/// Whether b is a line break: in bytes \n or \r, and in a str also \v, \f or
/// one of the separators 0x1c to 0x1e. These are the line breaks of
/// splitlines, which unlike Python's does not break a str at U+0085, U+2028
/// and U+2029.
pub inline fn isLineBreak(b: u8, comptime k: Kind) bool {
    return switch (k) {
        .str => (b -% 0x0a) < 4 or (b -% 0x1c) < 3,
        .bytes => b == '\n' or b == '\r',
    };
}

/// The offset of the first line break in p[0..len), or len if there is none
pub inline fn findLineBreak(p: [*]const u8, len: usize, comptime k: Kind) usize {
    var i: usize = 0;
    while (len - i >= 16) : (i += 16) {
        const b = lineBreaks(load(p, i), k);
        if (@reduce(.Or, b)) {
            const bits: u16 = @bitCast(b);
            return i + @ctz(bits);
        }
    }
    while (i < len) : (i += 1) {
        if (isLineBreak(p[i], k))
            return i;
    }
    return len;
}

// The lanes of v that hold an ASCII letter of the case whose letters start
// at lo: 'a' for lower case, 'A' for upper case
inline fn lettersFrom(comptime n: usize, v: @Vector(n, u8), comptime lo: u8) @Vector(n, bool) {
    return (v -% splatN(n, lo)) < splatN(n, 26);
}

// v with the ASCII letters of the case whose letters start at lo turned to
// the other case
inline fn swapped(comptime n: usize, v: @Vector(n, u8), comptime lo: u8) @Vector(n, u8) {
    return v ^ @select(u8, lettersFrom(n, v, lo), splatN(n, 0x20), splatN(n, 0));
}

/// Whether b is an ASCII letter of the case whose letters start at lo: 'a'
/// for lower case, 'A' for upper case
pub inline fn isLetterFrom(b: u8, comptime lo: u8) bool {
    return b -% lo < 26;
}

/// Whether p[0..len) has an ASCII letter of the case whose letters start at
/// lo: 'a' for lower case, 'A' for upper case
pub inline fn hasLetter(p: [*]const u8, len: usize, comptime lo: u8) bool {
    if (len < 8) {
        for (0..len) |i| {
            if (isLetterFrom(p[i], lo))
                return true;
        }
        return false;
    }
    // The last block overlaps the one before
    if (len < 16)
        return @reduce(.Or, lettersFrom(8, p[0..8].*, lo) | lettersFrom(8, p[len - 8 ..][0..8].*, lo));
    var i: usize = 0;
    // Four blocks of 16 bytes at a time, reduced as one, which costs less
    // than a reduction of 64 lanes
    while (len - i > 64) : (i += 64) {
        const b = lettersFrom(16, load(p, i), lo) | lettersFrom(16, load(p, i + 16), lo) |
            lettersFrom(16, load(p, i + 32), lo) | lettersFrom(16, load(p, i + 48), lo);
        if (@reduce(.Or, b))
            return true;
    }
    while (true) : (i += 16) {
        // The last block overlaps the one before
        if (len - i < 16)
            i = len - 16;
        if (@reduce(.Or, lettersFrom(16, load(p, i), lo)))
            return true;
        if (i == len - 16)
            return false;
    }
}

/// Writes p[0..len) to out, with the ASCII letters of the case whose letters
/// start at lo turned to the other case. out and p do not overlap.
pub inline fn swapLetters(out: [*]u8, p: [*]const u8, len: usize, comptime lo: u8) void {
    if (len < 8) {
        for (0..len) |i| {
            const c = p[i];
            out[i] = if (isLetterFrom(c, lo)) c ^ 0x20 else c;
        }
        return;
    }
    // The last block overlaps the one before and writes its bytes again
    if (len < 16) {
        out[0..8].* = swapped(8, p[0..8].*, lo);
        out[len - 8 ..][0..8].* = swapped(8, p[len - 8 ..][0..8].*, lo);
        return;
    }
    var i: usize = 0;
    while (len - i > 64) : (i += 64)
        out[i..][0..64].* = swapped(64, p[i..][0..64].*, lo);
    while (true) : (i += 16) {
        // The last block overlaps the one before and writes its bytes again
        if (len - i < 16)
            i = len - 16;
        out[i..][0..16].* = swapped(16, load(p, i), lo);
        if (i == len - 16)
            return;
    }
}

const hex_digits = "0123456789abcdef";

// The lower case hex digits of the values 0 to 15 in the lanes of v
inline fn hexDigits(comptime n: usize, v: @Vector(n, u8)) @Vector(n, u8) {
    return v + @select(u8, v < splatN(n, 10), splatN(n, '0'), splatN(n, 'a' - 10));
}

// The shuffle mask that takes the lanes of two vectors of n lanes in turn:
// lane 0 of the first, lane 0 of the second, lane 1 of the first and so on
fn alternate(comptime n: usize) [2 * n]i32 {
    var m: [2 * n]i32 = undefined;
    for (0..n) |j| {
        // A negative element ~x selects lane x of the second vector
        m[2 * j] = @intCast(j);
        m[2 * j + 1] = ~@as(i32, @intCast(j));
    }
    return m;
}

// Writes the two hex digits of each of the n bytes at p to out
inline fn hexBlock(comptime n: usize, out: [*]u8, p: [*]const u8) void {
    const v: @Vector(n, u8) = p[0..n].*;
    const hi = hexDigits(n, v >> @as(@Vector(n, u3), @splat(4)));
    const lo = hexDigits(n, v & splatN(n, 0xf));
    out[0 .. 2 * n].* = @shuffle(u8, hi, lo, alternate(n));
}

/// Writes the two lower case hex digits of each byte of p[0..len) to
/// out[0..2 * len), the high one first
pub inline fn hexEncode(out: [*]u8, p: [*]const u8, len: usize) void {
    if (len < 8) {
        for (0..len) |i| {
            out[2 * i] = hex_digits[p[i] >> 4];
            out[2 * i + 1] = hex_digits[p[i] & 0xf];
        }
        return;
    }
    // The last block overlaps the one before and writes its digits again
    if (len < 16) {
        hexBlock(8, out, p);
        hexBlock(8, out + 2 * (len - 8), p + len - 8);
        return;
    }
    var i: usize = 0;
    while (len - i > 16) : (i += 16)
        hexBlock(16, out + 2 * i, p + i);
    hexBlock(16, out + 2 * (len - 16), p + len - 16);
}

// The value of the hex digit c, of either case, or 0xff if c is not one
inline fn hexValue(c: u8) u8 {
    const d = c -% '0';
    if (d < 10)
        return d;
    const l = (c | 0x20) -% 'a';
    return if (l < 6) l + 10 else 0xff;
}

// The values of the hex digits in the lanes of v, as hexValue has them
inline fn hexValues(comptime n: usize, v: @Vector(n, u8)) @Vector(n, u8) {
    const d = v -% splatN(n, '0');
    // Bit 5 turns the upper case letters to lower case and no other byte to
    // a lower case letter
    const l = (v | splatN(n, 0x20)) -% splatN(n, 'a');
    const letter = @select(u8, l < splatN(n, 6), l +% splatN(n, 10), splatN(n, 0xff));
    return @select(u8, d < splatN(n, 10), d, letter);
}

// The shuffle mask that takes every second lane of a vector, from lane first
// on, for a vector of n lanes
fn everySecond(comptime n: usize, comptime first: i32) [n]i32 {
    var m: [n]i32 = undefined;
    for (0..n) |j|
        m[j] = 2 * @as(i32, @intCast(j)) + first;
    return m;
}

// Decodes the 2 * n hex digits at p into the n bytes at out, and returns
// false if a char is not a hex digit
inline fn hexDecodeBlock(comptime n: usize, out: [*]u8, p: [*]const u8) bool {
    const v = hexValues(2 * n, p[0 .. 2 * n].*);
    if (@reduce(.Or, v > splatN(2 * n, 0xf)))
        return false;
    const hi = @shuffle(u8, v, undefined, everySecond(n, 0));
    const lo = @shuffle(u8, v, undefined, everySecond(n, 1));
    out[0..n].* = (hi << @as(@Vector(n, u3), @splat(4))) | lo;
    return true;
}

/// Decodes the hex digits of p[0..2 * len), of either case and the high one
/// first, into out[0..len), and returns false if a char is not a hex digit
pub inline fn hexDecode(out: [*]u8, p: [*]const u8, len: usize) bool {
    if (len < 8) {
        for (0..len) |i| {
            const hi = hexValue(p[2 * i]);
            const lo = hexValue(p[2 * i + 1]);
            if ((hi | lo) > 0xf)
                return false;
            out[i] = (hi << 4) | lo;
        }
        return true;
    }
    // The last block overlaps the one before and writes its bytes again
    if (len < 16)
        return hexDecodeBlock(8, out, p) and hexDecodeBlock(8, out + len - 8, p + 2 * (len - 8));
    var i: usize = 0;
    while (len - i > 16) : (i += 16) {
        if (!hexDecodeBlock(16, out + i, p + 2 * i))
            return false;
    }
    return hexDecodeBlock(16, out + len - 16, p + 2 * (len - 16));
}

// The lanes of v that are ASCII white space, as isAsciiSpace has them
inline fn asciiSpaces(comptime n: usize, v: @Vector(n, u8), comptime k: Kind) @Vector(n, bool) {
    const spaces = (v -% splatN(n, 0x09)) < splatN(n, 5);
    return switch (k) {
        .str => spaces | ((v -% splatN(n, 0x1c)) < splatN(n, 5)),
        .bytes => spaces | (v == splatN(n, ' ')),
    };
}

/// Whether b is ASCII white space: \t, \n, \v, \f, \r or space, and in a str
/// also one of the separators 0x1c to 0x1f
pub inline fn isAsciiSpace(b: u8, comptime k: Kind) bool {
    return (b -% 0x09) < 5 or switch (k) {
        .str => (b -% 0x1c) < 5,
        .bytes => b == ' ',
    };
}

/// The classes of chars that isalnum, isalpha, isdecimal, isdigit,
/// isprintable and isspace test every char for
pub const CharClass = enum { alnum, alpha, decimal, printable, space };

/// Whether the byte b is an ASCII char in class, with the white space of k
pub inline fn byteInClass(b: u8, comptime class: CharClass, comptime k: Kind) bool {
    return switch (class) {
        .alnum => isLetterFrom(b | 0x20, 'a') or b -% '0' < 10,
        .alpha => isLetterFrom(b | 0x20, 'a'),
        .decimal => b -% '0' < 10,
        // Space to ~: space, the one separator that is printable, and the
        // letters, digits, punctuation and symbols, but no control char
        .printable => b -% ' ' < 0x5f,
        .space => isAsciiSpace(b, k),
    };
}

// The lanes of v that byteInClass has in class
inline fn inClassLanes(comptime n: usize, v: @Vector(n, u8), comptime class: CharClass, comptime k: Kind) @Vector(n, bool) {
    return switch (class) {
        .alnum => lettersFrom(n, v | splatN(n, 0x20), 'a') | ((v -% splatN(n, '0')) < splatN(n, 10)),
        .alpha => lettersFrom(n, v | splatN(n, 0x20), 'a'),
        .decimal => (v -% splatN(n, '0')) < splatN(n, 10),
        .printable => (v -% splatN(n, ' ')) < splatN(n, 0x5f),
        .space => asciiSpaces(n, v, k),
    };
}

/// Whether every byte of p[0..len) is an ASCII char in class, with the white
/// space of k
pub inline fn allInClass(p: [*]const u8, len: usize, comptime class: CharClass, comptime k: Kind) bool {
    if (len < 8) {
        for (0..len) |i| {
            if (!byteInClass(p[i], class, k))
                return false;
        }
        return true;
    }
    // The last block overlaps the one before
    if (len < 16)
        return @reduce(.And, inClassLanes(8, p[0..8].*, class, k) & inClassLanes(8, p[len - 8 ..][0..8].*, class, k));
    var i: usize = 0;
    // Four blocks of 16 bytes at a time, reduced as one, which costs less
    // than a reduction of 64 lanes
    while (len - i > 64) : (i += 64) {
        const b = inClassLanes(16, load(p, i), class, k) & inClassLanes(16, load(p, i + 16), class, k) &
            inClassLanes(16, load(p, i + 32), class, k) & inClassLanes(16, load(p, i + 48), class, k);
        if (!@reduce(.And, b))
            return false;
    }
    while (len - i > 16) : (i += 16) {
        if (!@reduce(.And, inClassLanes(16, load(p, i), class, k)))
            return false;
    }
    return @reduce(.And, inClassLanes(16, load(p, len - 16), class, k));
}

/// The number of words in p[0..len), the runs of bytes that are not ASCII
/// white space
pub inline fn asciiWords(p: [*]const u8, len: usize, comptime k: Kind) u64 {
    var total: u64 = 0;
    // 0xff in the lanes of the block before that are white space. There is
    // white space before the first block, so a word at the start counts.
    var prev = splat(0xff);
    var i: usize = 0;
    // A word starts at a byte that is not white space after one that is. A
    // lane counts one by subtracting 0xff, as in countMasked.
    while (len - i >= 16) {
        const rounds = @min((len - i) / 16, 255);
        var a = splat(0);
        for (0..rounds) |_| {
            const ws = mask(asciiSpaces(16, load(p, i), k));
            a -%= ~ws & before(prev, ws, 1);
            prev = ws;
            i += 16;
        }
        total += sum(a);
    }
    var space = prev[15] != 0;
    while (i < len) : (i += 1) {
        const ws = isAsciiSpace(p[i], k);
        total += @intFromBool(space and !ws);
        space = ws;
    }
    return total;
}

// The continuation bytes, 0x80 to 0xbf, are the bytes below -64 as i8
inline fn isCont(v: V) @Vector(16, bool) {
    return @as(VI, @bitCast(v)) < @as(VI, @splat(-64));
}

// isCont for one byte
inline fn isContByte(b: u8) bool {
    return @as(i8, @bitCast(b)) < -64;
}

// The number of continuation bytes in the blocks of the tuple vs
inline fn contBytes(vs: anytype) u64 {
    var a = splat(0);
    inline for (vs) |v| a -%= mask(isCont(v));
    return sum(a);
}

// The number of continuation bytes in a word of 8 bytes, counted without
// vectors: the bytes whose top bit is set and the bit below it is not
inline fn wordContBytes(b: [8]u8) u64 {
    const w: u64 = @bitCast(b);
    return @popCount(w & ~(w << 1) & 0x8080808080808080);
}

// 0xff in the lanes of block cur, after block prev, whose bytes break the
// rules of utf8proc_iterate
inline fn utf8Errors(prev: V, cur: V) V {
    const p1 = before(prev, cur, 1);
    const p2 = before(prev, cur, 2);
    const p3 = before(prev, cur, 3);
    // A continuation byte belongs where a lead byte is one lane back, a lead
    // byte of 3 or 4 bytes two lanes back or a lead byte of 4 bytes three
    // lanes back, and nowhere else
    const need = (p1 >= splat(0xc0)) | (p2 >= splat(0xe0)) | (p3 >= splat(0xf0));
    var err = need != isCont(cur);
    // No char starts with 0xc0 or 0xc1, which would make a char below 0x80,
    // or with 0xf5 or above
    err = err | ((cur & splat(0xfe)) == splat(0xc0)) | (cur >= splat(0xf5));
    // The byte after 0xe0 is 0xa0 or above, else the char is below 0x800, and
    // after 0xed it is below 0xa0, else the char is a surrogate. After 0xf0
    // it is 0x90 or above, else the char is below 0x10000, and after 0xf4 it
    // is below 0x90, else the char is above 0x10ffff.
    err = err | (p1 == @select(u8, cur < splat(0xa0), splat(0xe0), splat(0xed)));
    err = err | (p1 == @select(u8, cur < splat(0x90), splat(0xf0), splat(0xf4)));
    return mask(err);
}

// Whether every byte of v is ASCII, below 0x80
inline fn ascii(v: V) bool {
    return !@reduce(.Or, v >= splat(0x80));
}

// Nonzero lanes if block v ends in a char that needs more bytes: a lead byte
// in the last lane, a lead byte of 3 or 4 bytes in the lane before it or a
// lead byte of 4 bytes in the lane before that
inline fn incomplete(v: V) V {
    const limit: V = .{ 255, 255, 255, 255, 255, 255, 255, 255, 255, 255, 255, 255, 255, 0xef, 0xdf, 0xbf };
    return v -| limit;
}

// Whether p[0..r) is ASCII, for r below 16, from two loads that may overlap
inline fn asciiTail(p: [*]const u8, r: usize) bool {
    if (r >= 8) {
        const a = @as(*align(1) const u64, @ptrCast(p)).*;
        const b = @as(*align(1) const u64, @ptrCast(p + r - 8)).*;
        return (a | b) & 0x8080808080808080 == 0;
    }
    if (r >= 4) {
        const a = @as(*align(1) const u32, @ptrCast(p)).*;
        const b = @as(*align(1) const u32, @ptrCast(p + r - 4)).*;
        return (a | b) & 0x80808080 == 0;
    }
    if (r == 0)
        return true;
    return (p[0] | p[r / 2] | p[r - 1]) & 0x80 == 0;
}

/// The number of chars in p[0..len), or null if p[0..len) breaks the rules of
/// utf8proc_iterate. NUL is a char like any other.
pub fn utf8Chars(p: [*]const u8, len: usize) ?u64 {
    var i: usize = 0;
    // The block before, or zeros after a block of ASCII
    var prev = splat(0);
    var err = splat(0);
    // The number of continuation bytes, which belong to the char before them
    var conts: u64 = 0;
    while (len - i >= 64) : (i += 64) {
        const v0 = load(p, i);
        const v1 = load(p, i + 16);
        const v2 = load(p, i + 32);
        const v3 = load(p, i + 48);
        if (ascii(v0 | v1 | v2 | v3)) {
            // No char of the block before continues into an ASCII block
            err |= incomplete(prev);
            prev = splat(0);
            continue;
        }
        err |= utf8Errors(prev, v0) | utf8Errors(v0, v1) | utf8Errors(v1, v2) | utf8Errors(v2, v3);
        conts += contBytes(.{ v0, v1, v2, v3 });
        prev = v3;
    }
    while (len - i >= 16) : (i += 16) {
        const v = load(p, i);
        if (ascii(v)) {
            err |= incomplete(prev);
            prev = splat(0);
            continue;
        }
        err |= utf8Errors(prev, v);
        conts += contBytes(.{v});
        prev = v;
    }
    const r = len - i;
    if (asciiTail(p + i, r)) {
        err |= incomplete(prev);
    } else {
        // Zeros after the rest, which are ASCII, so a char that needs more
        // bytes than are left breaks the rules
        var buf: [16]u8 = @splat(0);
        @memcpy(buf[0..r], p[i..len]);
        const v: V = buf;
        err |= utf8Errors(prev, v);
        conts += contBytes(.{v});
    }
    if (@reduce(.Max, err) != 0)
        return null;
    return len - conts;
}

fn zig_str_utf8_chars(ptr: ?[*]const u8, n: i64) callconv(.c) i64 {
    const p = ptr orelse return 0;
    return if (utf8Chars(p, @intCast(n))) |chars| @intCast(chars) else -1;
}

/// The number of chars that start in p[0..len): the bytes that are not
/// continuation bytes
pub inline fn charStarts(p: [*]const u8, len: usize) u64 {
    // The continuation bytes are the bytes b where b & 0xc0 is 0x80
    return len - countMasked(p, len, 0xc0, 0x80);
}

fn zig_str_char_starts(ptr: ?[*]const u8, n: i64) callconv(.c) i64 {
    const p = ptr orelse return 0;
    return @intCast(charStarts(p, @intCast(n)));
}

/// The offset in p[0..len) of the char k chars after the char at p, or len
/// if p[0..len) holds k chars or fewer
pub inline fn skipChars(p: [*]const u8, len: usize, k: u64) usize {
    var left = k;
    var i: usize = 0;
    // Pass the blocks of 64 bytes, then of 16 and then the words of 8 in
    // which no more chars start than are left to skip. In n bytes of UTF-8
    // at least (n - 3) / 4 chars start, rounded up: 16 in 64 bytes, 4 in 16
    // and 2 in 8. A block of a size is only tried while that many are left.
    while (left >= 16 and len - i >= 64) : (i += 64) {
        const starts = 64 - contBytes(.{ load(p, i), load(p, i + 16), load(p, i + 32), load(p, i + 48) });
        if (starts > left)
            break;
        left -= starts;
    }
    while (left >= 4 and len - i >= 16) : (i += 16) {
        const starts = 16 - contBytes(.{load(p, i)});
        if (starts > left)
            break;
        left -= starts;
    }
    while (left >= 2 and len - i >= 8) : (i += 8) {
        const starts = 8 - wordContBytes(p[i..][0..8].*);
        if (starts > left)
            break;
        left -= starts;
    }
    while (i < len) : (i += 1) {
        if (!isContByte(p[i])) {
            if (left == 0)
                return i;
            left -= 1;
        }
    }
    return len;
}

fn zig_str_skip_chars(ptr: ?[*]const u8, n: i64, k: i64) callconv(.c) i64 {
    const p = ptr orelse return 0;
    return @intCast(skipChars(p, @intCast(n), @intCast(k)));
}

/// The offset in p[0..end) of the char k chars before the char or the end
/// at offset end, or 0 if p[0..end) holds k chars or fewer
pub inline fn skipCharsBack(p: [*]const u8, end: usize, k: u64) usize {
    var left = k;
    var i = end;
    // Pass the blocks of 64 bytes, then of 16 and then the words of 8 before
    // offset i in which fewer chars start than are left to skip, as in
    // skipChars. The char the walk ends at starts in the first block that
    // does not pass, or before all of them.
    while (left > 16 and i >= 64) : (i -= 64) {
        const starts = 64 - contBytes(.{ load(p, i - 64), load(p, i - 48), load(p, i - 32), load(p, i - 16) });
        if (starts >= left)
            break;
        left -= starts;
    }
    while (left > 4 and i >= 16) : (i -= 16) {
        const starts = 16 - contBytes(.{load(p, i - 16)});
        if (starts >= left)
            break;
        left -= starts;
    }
    while (left > 2 and i >= 8) : (i -= 8) {
        const starts = 8 - wordContBytes(p[i - 8 ..][0..8].*);
        if (starts >= left)
            break;
        left -= starts;
    }
    while (left > 0 and i > 0) {
        i -= 1;
        if (!isContByte(p[i]))
            left -= 1;
    }
    return i;
}

fn zig_str_skip_chars_back(ptr: ?[*]const u8, end: i64, k: i64) callconv(.c) i64 {
    const p = ptr orelse return 0;
    return @intCast(skipCharsBack(p, @intCast(end), @intCast(k)));
}

// What this file exports, for the tests of the loops
pub const c_exports = .{
    .{ "zig_str_utf8_chars", &zig_str_utf8_chars },
    .{ "zig_str_char_starts", &zig_str_char_starts },
    .{ "zig_str_skip_chars", &zig_str_skip_chars },
    .{ "zig_str_skip_chars_back", &zig_str_skip_chars_back },
};

comptime {
    common.exportAll(@This());
}
