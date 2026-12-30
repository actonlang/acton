// The NotImplemented bodies of zlib.act, with the flate of Zig's std.
// gzip.ext.zig has the same code for the gzip container: std builds
// each .ext.zig as a Zig module of its own, and a file can belong to only
// one module.

const std = @import("std");
const acton = @import("acton_zig");
const common = acton.common;

const Bytes = common.Bytes;
const flate = std.compress.flate;
const container: flate.Container = .zlib;

fn extInit() callconv(.c) void {}

fn deflate(gpa: std.mem.Allocator, input: []const u8) ![]u8 {
    // Text often compresses to less than a quarter, so start there
    var out = try std.Io.Writer.Allocating.initCapacity(gpa, input.len / 4 + 64);
    errdefer out.deinit();
    const window = try gpa.alloc(u8, flate.max_window_len);
    defer gpa.free(window);
    var compressor = try flate.Compress.init(&out.writer, window, container, .default);
    try compressor.writer.writeAll(input);
    try compressor.finish();
    return out.written();
}

// Decompresses one stream, which must be all of input
fn inflate(gpa: std.mem.Allocator, input: []const u8) ![]u8 {
    var in: std.Io.Reader = .fixed(input);
    const window = try gpa.alloc(u8, flate.max_window_len);
    defer gpa.free(window);
    var decompressor: flate.Decompress = .init(&in, container, window);
    const out = try decompressor.reader.allocRemaining(gpa, .unlimited);
    if (in.bufferedLen() != 0) return error.TrailingData;
    return out;
}

fn result(out: []const u8) *Bytes {
    const res = common.newBytes(out.len);
    @memcpy(common.bytesBuffer(res), out);
    return res;
}

pub fn compress(data: *Bytes) callconv(.c) *Bytes {
    const out = deflate(acton.gc.atomicAllocator(), common.bytesData(data)) catch |err| switch (err) {
        error.OutOfMemory => common.raise(&common.c.B_MemoryErrorG_methods, "OOM while compressing"),
        else => common.raiseValueErrorText("Cannot compress the data"),
    };
    return result(out);
}

pub fn decompress(data: *Bytes) callconv(.c) *Bytes {
    const out = inflate(acton.gc.atomicAllocator(), common.bytesData(data)) catch |err| switch (err) {
        error.OutOfMemory => common.raise(&common.c.B_MemoryErrorG_methods, "OOM while decompressing"),
        else => common.raiseValueErrorText("Invalid compressed data"),
    };
    return result(out);
}

pub const c_exports = .{
    .{ "stdQ_compressQ_zlibQ___ext_init__", &extInit },
    .{ "stdQ_compressQ_zlibQ_compress", &compress },
    .{ "stdQ_compressQ_zlibQ_decompress", &decompress },
};
