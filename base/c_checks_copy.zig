// Copies the C text of c_checks.zig out of the object that holds it: the bytes
// between the markers, which an object without LTO holds as they are.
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
    const start = std.mem.indexOf(u8, object, begin) orelse fail("no checks in {s}", .{args[1]});
    const text = object[start + begin.len ..];
    if (std.mem.indexOf(u8, text, begin) != null) fail("two sets of checks in {s}", .{args[1]});
    const n = std.mem.indexOf(u8, text, end) orelse fail("no end of the checks in {s}", .{args[1]});
    try cwd.writeFile(init.io, .{ .sub_path = args[2], .data = text[0..n] });
}

fn fail(comptime format: []const u8, args: anytype) noreturn {
    std.debug.print("c_checks_copy: " ++ format ++ "\n", args);
    std.process.exit(1);
}
