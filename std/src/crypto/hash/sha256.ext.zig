// The NotImplemented bodies of sha256.act, with SHA-256 from Zig's std. A
// Hasher keeps the state of Sha256 in a bytearray, so that --db saves and
// restores it.

const std = @import("std");
const acton = @import("acton_zig");
const common = acton.common;

const Bytes = common.Bytes;
const Bytearray = common.Bytearray;
const NoneType = common.Opaque("struct B_NoneType");
const Sha256 = std.crypto.hash.sha2.Sha256;

// struct stdQ_cryptoQ_hashQ_sha256Q_Hasher in the generated header of the
// module
pub const Hasher = extern struct {
    class: *const anyopaque,
    state: *Bytearray,

    pub const c_name = "struct stdQ_cryptoQ_hashQ_sha256Q_Hasher";
    pub const c_fields = .{ .state = "_state" };

    pub fn update(self: *Hasher, data: *Bytes) callconv(.c) ?*NoneType {
        common.eachChunk(data, sha256Of(self), updateChunk);
        return null;
    }

    // The digest of the data given so far. The padding goes into a copy of the
    // state, so the Hasher can take more data afterwards.
    pub fn finalize(self: *Hasher) callconv(.c) *Bytes {
        const digest = common.newBytes(Sha256.digest_length);
        common.bytesBuffer(digest)[0..Sha256.digest_length].* = sha256Of(self).peek();
        return digest;
    }
};

// The data of a bytes value is aligned as the collector aligns an object, to
// 16 bytes, which Sha256 needs, and so is the copy of it in the bytearray of
// a Hasher
fn sha256Of(self: *Hasher) *Sha256 {
    return @ptrCast(@alignCast(self.state.str));
}

fn extInit() callconv(.c) void {}

pub fn _new_state() callconv(.c) *Bytes {
    const state = common.newBytes(@sizeOf(Sha256));
    const sha256: *Sha256 = @ptrCast(@alignCast(common.bytesBuffer(state).ptr));
    sha256.* = Sha256.init(.{});
    return state;
}

fn updateChunk(sha256: *Sha256, chunk: []const u8) void {
    sha256.update(chunk);
}

pub fn hash(data: *Bytes) callconv(.c) *Bytes {
    var sha256 = Sha256.init(.{});
    common.eachChunk(data, &sha256, updateChunk);
    const digest = common.newBytes(Sha256.digest_length);
    sha256.final(common.bytesBuffer(digest)[0..Sha256.digest_length]);
    return digest;
}

pub const c_exports = .{
    .{ "stdQ_cryptoQ_hashQ_sha256Q___ext_init__", &extInit },
    .{ "stdQ_cryptoQ_hashQ_sha256Q__new_state", &_new_state },
    .{ "stdQ_cryptoQ_hashQ_sha256Q_HasherD_update", &Hasher.update },
    .{ "stdQ_cryptoQ_hashQ_sha256Q_HasherD_finalize", &Hasher.finalize },
    .{ "stdQ_cryptoQ_hashQ_sha256Q_hash", &hash },
};
