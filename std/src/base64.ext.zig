// The NotImplemented bodies of base64.act, with the codec of Zig's std

const std = @import("std");
const acton = @import("acton_zig");
const common = acton.common;

const Bytes = common.Bytes;

fn extInit() callconv(.c) void {}

pub fn encode(data: *Bytes) callconv(.c) *Bytes {
    const encoder = std.base64.standard.Encoder;
    const in = common.bytesData(data);
    const res = common.newBytes(encoder.calcSize(in.len));
    _ = encoder.encode(common.bytesBuffer(res), in);
    return res;
}

// calcSizeForSlice checks only the length and the padding at the end, so
// decode still fails on a char outside the alphabet or padding in the middle
pub fn decode(data: *Bytes) callconv(.c) *Bytes {
    const decoder = std.base64.standard.Decoder;
    const in = common.bytesData(data);
    const n = decoder.calcSizeForSlice(in) catch invalid();
    const res = common.newBytes(n);
    decoder.decode(common.bytesBuffer(res), in) catch invalid();
    return res;
}

fn invalid() noreturn {
    common.ValueError.raise("Invalid base64 input data", .{});
}

pub const c_exports = .{
    .{ "stdQ_base64Q___ext_init__", &extInit },
    .{ "stdQ_base64Q_encode", &encode },
    .{ "stdQ_base64Q_decode", &decode },
};
