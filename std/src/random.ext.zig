// The NotImplemented bodies of random.act. randint draws from the per-thread
// generator behind env.random, which builtin/env.h gives as B_EnvRandom_fill,
// without an EnvRandom: it belongs to the old interface, which takes none.

const std = @import("std");
const acton = @import("acton_zig");
const common = acton.common;

// What this file uses of C and of base
pub const c = struct {
    pub extern fn B_EnvRandom_fill(buf: *anyopaque, len: usize) void;
};

fn extInit() callconv(.c) void {}

fn fill(_: *anyopaque, buf: []u8) void {
    c.B_EnvRandom_fill(buf.ptr, buf.len);
}

// A value in [min, max), every one as likely as the others
pub fn randint(min: i64, max: i64) callconv(.c) i64 {
    if (min >= max) common.ValueError.raise("min value must be smaller than max", .{});
    const generator: std.Random = .{ .ptr = undefined, .fillFn = fill };
    return generator.intRangeLessThan(i64, min, max);
}

pub const c_exports = .{
    .{ "stdQ_randomQ___ext_init__", &extInit },
    .{ "stdQ_randomQ_randint", &randint },
};
