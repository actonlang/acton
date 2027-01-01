const std = @import("std");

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
    _ = @import("builtin/flatdict.zig");
    _ = @import("builtin/float.zig");
    _ = @import("builtin/function.zig");
    _ = @import("builtin/hasher.zig");
    _ = @import("builtin/idict.zig");
    _ = @import("builtin/ilist.zig");
    _ = @import("builtin/int.zig");
    _ = @import("builtin/iterator.zig");
    _ = @import("builtin/iset.zig");
    _ = @import("builtin/list.zig");
    _ = @import("builtin/none.zig");
    _ = @import("builtin/process.zig");
    _ = @import("builtin/range.zig");
    _ = @import("builtin/registration.zig");
    _ = @import("builtin/serialize.zig");
    _ = @import("builtin/set.zig");
    _ = @import("builtin/slice.zig");
    _ = @import("builtin/staticWitnesses.zig");
    _ = @import("builtin/str.zig");
    _ = @import("builtin/str_format.zig");
    _ = @import("builtin/str_simd.zig");
    _ = @import("builtin/tuple.zig");
    _ = @import("src/file.ext.zig");
    _ = @import("src/logging.ext.zig");
    _ = @import("src/net.ext.zig");
    _ = @import("src/testing.ext.zig");
    _ = @import("src/time.ext.zig");

    // The processors that sme.zig has a matrix product for
    const target = @import("builtin").target;
    if (target.os.tag == .macos and target.cpu.arch == .aarch64) _ = @import("builtin/sme.zig");
}

// Wyhash.update for C that hashes into a hasher of base
export fn zig_hash_wyhash_update(hasher: *std.hash.Wyhash, ptr: [*]const u8, len: usize) callconv(.c) void {
    hasher.update(ptr[0..len]);
}
