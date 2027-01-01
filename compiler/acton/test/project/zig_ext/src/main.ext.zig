// The NotImplemented bodies of main.act. helper.zig holds the number that
// twice adds.

const helper = @import("helper.zig");

pub fn twice(n: i64) i64 {
    return 2 * n + helper.extra;
}
