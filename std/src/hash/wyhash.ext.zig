// The NotImplemented bodies of wyhash.act, with Wyhash from Zig's std. A
// Hasher keeps the state of Wyhash in a bytearray, so that --db saves and
// restores it.

const std = @import("std");
const acton = @import("acton_zig");
const common = acton.common;

const Bytes = common.Bytes;
const Bytearray = common.Bytearray;
const NoneType = common.Opaque("struct B_NoneType");
const Wyhash = std.hash.Wyhash;

// struct stdQ_hashQ_wyhashQ_Hasher in the generated header of the module
pub const Hasher = extern struct {
    class: *const anyopaque,
    state: *Bytearray,

    pub const c_name = "struct stdQ_hashQ_wyhashQ_Hasher";
    pub const c_fields = .{ .state = "_state" };

    pub fn update(self: *Hasher, data: *Bytes) callconv(.c) ?*NoneType {
        common.eachChunk(data, wyhashOf(self), updateChunk);
        return null;
    }

    pub fn finalize(self: *Hasher) callconv(.c) u64 {
        return wyhashOf(self).final();
    }
};

// The data of a bytes value is aligned as the collector aligns an object,
// which Wyhash needs, and so is the copy of it in the bytearray of a Hasher
fn wyhashOf(self: *Hasher) *Wyhash {
    return @ptrCast(@alignCast(self.state.str));
}

fn extInit() callconv(.c) void {}

pub fn _new_state(seed: u64) callconv(.c) *Bytes {
    const state = common.newBytes(@sizeOf(Wyhash));
    const wyhash: *Wyhash = @ptrCast(@alignCast(common.bytesBuffer(state).ptr));
    wyhash.* = Wyhash.init(seed);
    return state;
}

fn updateChunk(wyhash: *Wyhash, chunk: []const u8) void {
    wyhash.update(chunk);
}

pub fn hash(seed: u64, data: *Bytes) callconv(.c) u64 {
    return Wyhash.hash(seed, common.bytesData(data));
}

pub const c_exports = .{
    .{ "stdQ_hashQ_wyhashQ___ext_init__", &extInit },
    .{ "stdQ_hashQ_wyhashQ__new_state", &_new_state },
    .{ "stdQ_hashQ_wyhashQ_HasherD_update", &Hasher.update },
    .{ "stdQ_hashQ_wyhashQ_HasherD_finalize", &Hasher.finalize },
    .{ "stdQ_hashQ_wyhashQ_hash", &hash },
};
