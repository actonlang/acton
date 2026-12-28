// Copies the C text of c_checks.zig out of the object that holds it: the bytes
// between the markers, which an object without LTO holds as they are. A
// backend can leave more than one copy, and parts of the text without the end
// marker: the copies must be the same, and the parts don't count.
//
// c_checks_copy OBJECT OUTPUT

const std = @import("std");

const begin = "@@ACTON-C-CHECKS-BEGIN@@\n";
const end = "@@ACTON-C-CHECKS-END@@";

pub fn main(init: std.process.Init) !void {
    const arena = init.arena.allocator();
    const args = try init.minimal.args.toSlice(arena);
    if (args.len != 3) fail("usage: c_checks_copy OBJECT OUTPUT", .{});
    const cwd = std.Io.Dir.cwd();
    const object = try cwd.readFileAlloc(init.io, args[1], arena, .unlimited);
    var checks: ?[]const u8 = null;
    var rest = object;
    while (std.mem.indexOf(u8, rest, begin)) |start| {
        const after = rest[start + begin.len ..];
        const next = std.mem.indexOf(u8, after, begin) orelse after.len;
        rest = after[next..];
        const n = std.mem.indexOf(u8, after[0..next], end) orelse continue;
        const text = after[0..n];
        if (checks) |c| {
            if (!std.mem.eql(u8, c, text)) fail("two different sets of checks in {s}", .{args[1]});
        } else checks = text;
    }
    const text = checks orelse fail("no checks in {s}", .{args[1]});
    try cwd.writeFile(init.io, .{ .sub_path = args[2], .data = text });
}

fn fail(comptime format: []const u8, args: anytype) noreturn {
    std.debug.print("c_checks_copy: " ++ format ++ "\n", args);
    std.process.exit(1);
}
