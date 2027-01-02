// The NotImplemented bodies of md5.act, with MD5 from Zig's std. A Hasher
// keeps the state of Md5 in a bytearray, so that --db saves and restores it.

const std = @import("std");
const acton = @import("acton_zig");
const common = acton.common;

const Bytes = common.Bytes;
const Bytearray = common.Bytearray;
const NoneType = common.Opaque("struct B_NoneType");
const Md5 = std.crypto.hash.Md5;

// struct stdQ_cryptoQ_hashQ_md5Q_Hasher in the generated header of the module
pub const Hasher = extern struct {
    class: *const anyopaque,
    state: *Bytearray,

    pub const c_name = "struct stdQ_cryptoQ_hashQ_md5Q_Hasher";
    pub const c_fields = .{ .state = "_state" };

    pub fn update(self: *Hasher, data: *Bytes) ?*NoneType {
        common.eachChunk(data, md5Of(self), updateChunk);
        return null;
    }

    pub fn finalize(self: *Hasher) *Bytes {
        const digest = common.newBytes(Md5.digest_length);
        md5Of(self).final(common.bytesBuffer(digest)[0..Md5.digest_length]);
        return digest;
    }
};

// The data of a bytes value is aligned as the collector aligns an object,
// which Md5 needs, and so is the copy of it in the bytearray of a Hasher
fn md5Of(self: *Hasher) *Md5 {
    return @ptrCast(@alignCast(self.state.str));
}

pub fn _new_state() *Bytes {
    const state = common.newBytes(@sizeOf(Md5));
    const md5: *Md5 = @ptrCast(@alignCast(common.bytesBuffer(state).ptr));
    md5.* = Md5.init(.{});
    return state;
}

fn updateChunk(md5: *Md5, chunk: []const u8) void {
    md5.update(chunk);
}
