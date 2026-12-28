const std = @import("std");

const acton = @import("acton.zig");
const gc = @import("rts/gc.zig");

// This is base's own compilation, where common.exportAll exports the
// symbols of base's Zig files
pub const acton_base = {};

// Ends the program for a safety check that fails in a generated module
// (rt.zig), which has no panic handler of its own
export fn acton_zig_panic(message: [*]const u8, len: usize) callconv(.c) noreturn {
    @panic(message[0..len]);
}

comptime {
    _ = @import("builtin/array.zig");
    _ = @import("builtin/bigint.zig");
    _ = @import("builtin/bitarray.zig");
    _ = @import("builtin/bitset.zig");
    _ = @import("builtin/env.zig");
    _ = @import("builtin/env_rts.zig");
    _ = @import("builtin/bool.zig");
    _ = @import("builtin/builtin_functions.zig");
    _ = @import("builtin/cell.zig");
    _ = @import("builtin/class_hierarchy.zig");
    _ = @import("builtin/complex.zig");
    _ = @import("builtin/cptr.zig");
    _ = @import("builtin/dict.zig");
    _ = @import("builtin/exceptions.zig");
    _ = @import("builtin/float.zig");
    _ = @import("builtin/function.zig");
    _ = @import("builtin/hasher.zig");
    _ = @import("builtin/idict.zig");
    _ = @import("builtin/ilist.zig");
    _ = @import("builtin/int.zig");
    _ = @import("builtin/iterator.zig");
    _ = @import("builtin/iset.zig");
    _ = @import("builtin/none.zig");
    _ = @import("builtin/range.zig");
    _ = @import("builtin/registration.zig");
    _ = @import("builtin/serialize.zig");
    _ = @import("builtin/set.zig");
    _ = @import("builtin/slice.zig");
    _ = @import("builtin/staticWitnesses.zig");
    _ = @import("builtin/str.zig");
    _ = @import("builtin/str_simd.zig");
    _ = @import("builtin/tuple.zig");

    // The processors that sme.zig has a matrix product for
    const target = @import("builtin").target;
    if (target.os.tag == .macos and target.cpu.arch == .aarch64) _ = @import("builtin/sme.zig");
}

const flate = std.compress.flate;

fn flateCompress(gpa: std.mem.Allocator, input: []const u8, container: flate.Container) ![]u8 {
    // Text often compresses to less than a quarter, so start there
    var out = try std.Io.Writer.Allocating.initCapacity(gpa, input.len / 4 + 64);
    errdefer out.deinit();
    const window = try gpa.alloc(u8, flate.max_window_len);
    defer gpa.free(window);
    var compress = try flate.Compress.init(&out.writer, window, container, .default);
    try compress.writer.writeAll(input);
    try compress.finish();
    return out.written();
}

// Decompress one stream, which must be all of input
fn flateDecompress(gpa: std.mem.Allocator, input: []const u8, container: flate.Container) ![]u8 {
    var in: std.Io.Reader = .fixed(input);
    const window = try gpa.alloc(u8, flate.max_window_len);
    defer gpa.free(window);
    var decompress: flate.Decompress = .init(&in, container, window);
    const out = try decompress.reader.allocRemaining(gpa, .unlimited);
    if (in.bufferedLen() != 0) {
        return error.TrailingData;
    }
    return out;
}

fn decompressBytes(data: *acton.bytes, container: flate.Container) *acton.bytes {
    const out = flateDecompress(gc.atomicAllocator(), acton.bytes_data(data), container) catch |err| {
        if (err == error.OutOfMemory) {
            acton.raise_MemoryError("OOM while decompressing");
        } else {
            acton.raise_ValueError("Invalid compressed data");
        }
        unreachable; // raise above does longjmp so this is unreachable
    };
    const res = acton.new_bytes(out.len);
    @memcpy(@constCast(res.bytes.?[0..out.len]), out);
    return res;
}

fn compressBytes(data: *acton.bytes, container: flate.Container) *acton.bytes {
    const out = flateCompress(gc.atomicAllocator(), acton.bytes_data(data), container) catch |err| {
        if (err == error.OutOfMemory) {
            acton.raise_MemoryError("OOM while compressing");
        } else {
            acton.raise_ValueError("Cannot compress the data");
        }
        unreachable; // raise above does longjmp so this is unreachable
    };
    const res = acton.new_bytes(out.len);
    @memcpy(@constCast(res.bytes.?[0..out.len]), out);
    return res;
}

export fn stdQ_compressQ_gzipQ_compress(data: *acton.bytes) callconv(.c) *acton.bytes {
    return compressBytes(data, .gzip);
}

export fn stdQ_compressQ_zlibQ_compress(data: *acton.bytes) callconv(.c) *acton.bytes {
    return compressBytes(data, .zlib);
}

export fn stdQ_compressQ_gzipQ_decompress(data: *acton.bytes) callconv(.c) *acton.bytes {
    return decompressBytes(data, .gzip);
}

export fn stdQ_compressQ_zlibQ_decompress(data: *acton.bytes) callconv(.c) *acton.bytes {
    return decompressBytes(data, .zlib);
}

// Secure randomness behind env.random. Each thread has its own ChaCha8
// generator with forward secrecy, seeded on first use from the operating
// system through std.Io's randomSecure, which makes a syscall every time and
// has no weak fallback. The per-thread state avoids the global mutex that
// std.Io.random takes on threads that Zig did not start, which is all of ours.
// Returns false if the operating system could not provide a seed; the buffer
// is then left untouched and a later call tries to seed again.
const Csprng = std.Random.DefaultCsprng;
threadlocal var env_random_csprng: ?Csprng = null;

export fn zig_env_random_fill(buf: ?[*]u8, len: usize) callconv(.c) bool {
    if (len == 0) return true;
    if (env_random_csprng == null) {
        var seed: [Csprng.secret_seed_length]u8 = undefined;
        const io = std.Io.Threaded.global_single_threaded.io();
        io.randomSecure(&seed) catch return false;
        env_random_csprng = Csprng.init(seed);
        std.crypto.secureZero(u8, &seed);
    }
    env_random_csprng.?.fill(buf.?[0..len]);
    return true;
}

// Wyhash.update for the hasher class of base, which str.c and iset.zig call
export fn zig_hash_wyhash_update(hasher: *std.hash.Wyhash, ptr: [*]const u8, len: usize) callconv(.c) void {
    hasher.update(ptr[0..len]);
}
