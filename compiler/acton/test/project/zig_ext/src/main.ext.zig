// The NotImplemented bodies of main.act. helper.zig holds the number that
// twice adds.

const helper = @import("helper.zig");

fn extInit() callconv(.c) void {}

pub fn twice(n: i64) callconv(.c) i64 {
    return 2 * n + helper.extra;
}

pub const c_exports = .{
    .{ "zig_extQ_mainQ___ext_init__", &extInit },
    .{ "zig_extQ_mainQ_twice", &twice },
};
