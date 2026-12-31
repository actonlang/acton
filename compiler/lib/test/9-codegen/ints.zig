const std = @import("std");
const rt = @import("acton_zig").rt;
const B = @import("__builtin__");
var int64_min: i64 = 0;
var int64_max: i64 = 0;
var int32_min: i32 = 0;
var int32_max: i32 = 0;
var int16_min: i16 = 0;
var int16_max: i16 = 0;
var int8_min: i8 = 0;
var int8_max: i8 = 0;
var uint64_min: u64 = 0;
var uint64_max: u64 = 0;
var uint32_min: u32 = 0;
var uint32_max: u32 = 0;
var uint16_min: u16 = 0;
var uint16_max: u16 = 0;
var uint8_min: u8 = 0;
var uint8_max: u8 = 0;
var bigint_small: ?*B.bigint = null;
var bigint_neg_small: ?*B.bigint = null;
var bigint_i64_max: ?*B.bigint = null;
var bigint_i64_min: ?*B.bigint = null;
var bigint_i64_underflow: ?*B.bigint = null;
var bigint_u64_edge: ?*B.bigint = null;
var bigint_u64_edge_minus1: ?*B.bigint = null;
var bigint_u64_overflow: ?*B.bigint = null;
var xint_i64_min_minus1: ?*B.bigint = null;

fn __init___g0() void {
    @setEvalBranchQuota(2230);
    int64_min = -9223372036854775808;
    int64_max = 9223372036854775807;
    int32_min = -2147483648;
    int32_max = 2147483647;
    int16_min = -32768;
    int16_max = 32767;
    int8_min = -128;
    int8_max = 127;
    uint64_min = 0;
    uint64_max = 18446744073709551615;
    uint32_min = 0;
    uint32_max = 4294967295;
    uint16_min = 0;
    uint16_max = 65535;
    uint8_min = 0;
    uint8_max = 255;
    bigint_small = @ptrCast(@alignCast(B.bigint.fromatom(@ptrCast(@alignCast(B.int.box(42))))));
    bigint_neg_small = @ptrCast(@alignCast(B.bigint.fromatom(@ptrCast(@alignCast(B.int.box(-1))))));
    bigint_i64_max = @ptrCast(@alignCast(B.bigint.fromatom(@ptrCast(@alignCast(B.int.box(9223372036854775807))))));
    bigint_i64_min = @ptrCast(@alignCast(B.bigint.fromatom(@ptrCast(@alignCast(B.int.box(-9223372036854775808))))));
    bigint_i64_underflow = @ptrCast(@alignCast(rt.bigintText("-9223372036854775809")));
    bigint_u64_edge = B.bigint.new(@ptrCast(@alignCast(B.u64.box(18446744073709551615))), null);
    bigint_u64_edge_minus1 = B.bigint.new(@ptrCast(@alignCast(B.u64.box(18446744073709551614))), null);
    bigint_u64_overflow = @ptrCast(@alignCast(rt.bigintText("18446744073709551616")));
    xint_i64_min_minus1 = @ptrCast(@alignCast(rt.bigintText("-9223372036854775809")));
}

var done: c_int = 0;

fn __init__() callconv(.c) void {
    if (done != 0) return;
    done = 1;
    __init___g0();
}

comptime { @export(&int64_min, .{ .name = "intsQ_int64_min" }); }
comptime { @export(&int64_max, .{ .name = "intsQ_int64_max" }); }
comptime { @export(&int32_min, .{ .name = "intsQ_int32_min" }); }
comptime { @export(&int32_max, .{ .name = "intsQ_int32_max" }); }
comptime { @export(&int16_min, .{ .name = "intsQ_int16_min" }); }
comptime { @export(&int16_max, .{ .name = "intsQ_int16_max" }); }
comptime { @export(&int8_min, .{ .name = "intsQ_int8_min" }); }
comptime { @export(&int8_max, .{ .name = "intsQ_int8_max" }); }
comptime { @export(&uint64_min, .{ .name = "intsQ_uint64_min" }); }
comptime { @export(&uint64_max, .{ .name = "intsQ_uint64_max" }); }
comptime { @export(&uint32_min, .{ .name = "intsQ_uint32_min" }); }
comptime { @export(&uint32_max, .{ .name = "intsQ_uint32_max" }); }
comptime { @export(&uint16_min, .{ .name = "intsQ_uint16_min" }); }
comptime { @export(&uint16_max, .{ .name = "intsQ_uint16_max" }); }
comptime { @export(&uint8_min, .{ .name = "intsQ_uint8_min" }); }
comptime { @export(&uint8_max, .{ .name = "intsQ_uint8_max" }); }
comptime { @export(&bigint_small, .{ .name = "intsQ_bigint_small" }); }
comptime { @export(&bigint_neg_small, .{ .name = "intsQ_bigint_neg_small" }); }
comptime { @export(&bigint_i64_max, .{ .name = "intsQ_bigint_i64_max" }); }
comptime { @export(&bigint_i64_min, .{ .name = "intsQ_bigint_i64_min" }); }
comptime { @export(&bigint_i64_underflow, .{ .name = "intsQ_bigint_i64_underflow" }); }
comptime { @export(&bigint_u64_edge, .{ .name = "intsQ_bigint_u64_edge" }); }
comptime { @export(&bigint_u64_edge_minus1, .{ .name = "intsQ_bigint_u64_edge_minus1" }); }
comptime { @export(&bigint_u64_overflow, .{ .name = "intsQ_bigint_u64_overflow" }); }
comptime { @export(&xint_i64_min_minus1, .{ .name = "intsQ_xint_i64_min_minus1" }); }
comptime { @export(&done, .{ .name = "intsQ_done$" }); }
comptime { @export(&__init__, .{ .name = "intsQ___init__" }); }
