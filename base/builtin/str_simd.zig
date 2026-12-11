// Vector loops for the str, bytes and bytearray methods in str.c. Each takes a
// pointer and a length. The vectors are 16 bytes, the width of NEON and of the
// SSE in x86_64_v2, which the default targets of every platform have.
//
// The helpers are inline, as a Debug build, which compiles this file without
// optimization, would otherwise call them for every block.

const V = @Vector(16, u8);

inline fn load(p: [*]const u8, i: usize) V {
    return p[i..][0..16].*;
}

inline fn splat(c: u8) V {
    return @splat(c);
}

// 0xff in the lanes where b is true and 0 in the others
inline fn mask(b: @Vector(16, bool)) V {
    return @select(u8, b, splat(0xff), splat(0));
}

inline fn sum(v: V) u64 {
    return @reduce(.Add, @as(@Vector(16, u16), v));
}

/// The number of bytes in p[0..n) that are c
export fn zig_str_count_byte(ptr: ?[*]const u8, n: i64, c: u8) callconv(.c) i64 {
    const p = ptr orelse return 0;
    const len: usize = @intCast(n);
    const needle = splat(c);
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
            a0 -%= mask(load(p, i) == needle);
            a1 -%= mask(load(p, i + 16) == needle);
            a2 -%= mask(load(p, i + 32) == needle);
            a3 -%= mask(load(p, i + 48) == needle);
            i += 64;
        }
        total += sum(a0) + sum(a1) + sum(a2) + sum(a3);
    }
    var a = splat(0);
    while (len - i >= 16) : (i += 16) {
        a -%= mask(load(p, i) == needle);
    }
    total += sum(a);
    while (i < len) : (i += 1) {
        total += @intFromBool(p[i] == c);
    }
    return @intCast(total);
}
