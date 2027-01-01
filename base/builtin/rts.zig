// The runtime system in C: the functions of it that several files of base
// call. ../c_checks.zig checks them against the headers in ../rts.

const std = @import("std");
const common = @import("common.zig");
const uv = @import("uv.zig");

// What several files use of the runtime system
pub const c = struct {
    pub extern fn get_self() ?*common.Actor;
    pub extern fn get_uv_loop() *uv.Loop;
    pub extern fn pin_actor_affinity() void;
    pub extern fn set_actor_affinity(worker: c_int) void;
    pub extern fn acton_malloc_rescanned(size: usize) ?*anyopaque;

    // rts/io.c
    pub extern fn alloc_buffer(handle: *uv.Handle, size: usize, buf: *uv.Buf) void;
    pub extern fn io_close(handle: *uv.Handle) void;
    pub extern fn io_request_free(request: *anyopaque) void;
    pub extern fn io_stream_write(stream: *uv.Stream, data: [*]c_char, len: usize, owner: *anyopaque, cb: *const uv.WriteCb) c_int;

    // rts/log.c
    pub extern fn log_log(level: c_int, file: [*:0]const u8, line: c_int, fmt: [*:0]const u8, ...) void;
};

// The levels of rts/log.h that base logs at
pub const Level = enum(c_int) { debug = 1, warn = 3, err = 4 };

pub const c_values = .{
    .{ "LOG_DEBUG", @intFromEnum(Level.debug) },
    .{ "LOG_WARN", @intFromEnum(Level.warn) },
    .{ "LOG_ERROR", @intFromEnum(Level.err) },
};

// Logs, from the line src, the text that std.fmt prints args to by format, of
// which it shows the first 1024 bytes. It allocates nothing.
pub fn log(src: std.builtin.SourceLocation, level: Level, comptime format: []const u8, args: anytype) void {
    var buf: [1024]u8 = undefined;
    var writer: std.Io.Writer = .fixed(&buf);
    writer.print(format, args) catch {};
    c.log_log(@intFromEnum(level), src.file, @intCast(src.line), "%.*s", @as(c_int, @intCast(writer.end)), &buf);
}
