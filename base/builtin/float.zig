// The type float: its constructor, __init__, serialization, str and repr and
// the protocol witness methods. Generic code calls the witness methods;
// concrete code does the arithmetic inline and calls float_pow of float.h
// for **.
//
// float.h is what C sees of float: the box struct, the box functions and
// float_pow, which generated C inlines, and the declarations of what this
// file exports. ../c_checks.zig checks them against the Zig code.
//
// A raise longjmps out of the Zig frames that called it. Zig knows nothing of
// that, so no defer or errdefer may wait in a function that can raise.

const std = @import("std");
const common = @import("common.zig");
const int = @import("int.zig");
const str_format = @import("str_format.zig");
const Bool = @import("bool.zig").Bool;
const bigint = @import("bigint.zig");
const Complex = @import("complex.zig").Complex;

const Word = common.Word;
const Class = common.Class;
const Str = common.Str;
const State = common.State;
const Atom = common.Opaque("struct B_atom");
const NoneType = common.Opaque("struct B_NoneType");

// FLOAT_ID in registration.h
const serial_id = 3;

pub const c_values = .{.{ "FLOAT_ID", serial_id }};

// struct B_float in float.h
pub const Float = extern struct {
    class: *Class,
    val: f64,

    pub const c_name = "struct B_float";

    // toB_float in float.h makes boxes the same way, with acton_new and
    // GC_I_PTRFREE. Keep the two in step. toB_float is static inline, which
    // Zig cannot call.
    pub inline fn box(x: f64) *Float {
        return common.new(Float{ .class = &c.B_floatG_methods, .val = x });
    }

    // The atom a as a float
    fn new(a: ?*Atom) callconv(.c) f64 {
        inline for (int.types) |t| {
            const class = @extern(*Class, .{ .name = "B_" ++ t.name ++ "G_methods" });
            if (common.isInstance(a, class)) return @floatFromInt(int.value(t.T, a));
        }
        if (common.isInstance(a, &c.B_bigintG_methods)) return fromBigint(&@as(*bigint.Bigint, @ptrCast(@alignCast(a))).val);
        if (common.isInstance(a, &c.B_floatG_methods)) return @as(*Float, @ptrCast(@alignCast(a))).val;
        if (common.isInstance(a, &c.B_boolG_methods)) return if (@as(*Bool, @ptrCast(@alignCast(a))).val) 1.0 else 0.0;
        if (common.isInstance(a, &c.B_strG_methods)) return fromStr(@ptrCast(@alignCast(a)));
        common.raise(&c.B_ValueErrorG_methods, "float(): unsupported atom type");
    }

    // Returns None, which is NULL
    pub fn __init__(self: *Float, a: ?*Atom) callconv(.c) ?*NoneType {
        self.val = new(a);
        return null;
    }

    // The bigint z as a float, summed from its lowest limb up
    pub fn fromBigint(z: *const bigint.Zz) f64 {
        if (z.size == 0) return 0.0;
        if (@abs(z.size) > 16) common.raise(&c.B_ValueErrorG_methods, "float(): int value too big for type float");
        var p: f64 = 1.0;
        var r: f64 = 0.0;
        for (z.limbs()) |limb| {
            r += @as(f64, @floatFromInt(limb)) * p;
            p *= 18446744073709551616.0; // 2^64
        }
        return if (z.size < 0) -r else r;
    }

    // The float literal s. strtod takes a C string, so it parses a copy of the
    // str with a NUL after it, on the stack unless the str is long. A NUL in the
    // str ends the C string before the end of the str, so strtod cannot parse
    // all of it and the str is no float literal. strtod skips leading space, as
    // sscanf with %lf does.
    fn fromStr(s: *Str) f64 {
        var small: [64]u8 = undefined;
        const n: usize = @intCast(s.nbytes);
        const cs: [*]u8 = if (n < small.len) &small else @ptrCast(c.malloc(n + 1) orelse common.raiseNoMemory());
        c.actStrCopyTo(cs, s);
        cs[n] = 0;
        var end: [*:0]u8 = undefined;
        const x = c.strtod(@ptrCast(cs), &end);
        const parsed = @intFromPtr(end) - @intFromPtr(cs);
        if (cs != @as([*]u8, &small)) c.free(cs);
        if (parsed > 0 and parsed == n) return x;
        common.raise(&c.B_ValueErrorG_methods, "float_fromatom(): invalid str literal for type float");
    }

    pub fn __serialize__(self: *Float, state: *State) callconv(.c) void {
        c.@"$val_serialize"(serial_id, &self.val, state);
    }

    // The value comes back in the bits of a word
    pub fn __deserialize__(_: ?*Float, state: *State) callconv(.c) *Float {
        return box(@bitCast(@intFromPtr(c.@"$val_deserialize"(state))));
    }

    // str and repr, which are the same
    fn text(self: *Float) callconv(.c) *Str {
        return str_format.format("%g", &.{.of(self.val)});
    }
};

const ShowD_float = opaque {
    pub const c_name = "struct B_ShowD_float";

    pub fn __str__(_: ?*ShowD_float, x: *Float) callconv(.c) *Str {
        return x.text();
    }

    pub fn __repr__(_: ?*ShowD_float, x: *Float) callconv(.c) *Str {
        return x.text();
    }
};

// As B_float_bool in float.h
const BoolD_float = opaque {
    pub const c_name = "struct B_BoolD_float";

    pub fn __bool__(_: ?*BoolD_float, x: *Float) callconv(.c) bool {
        return x.val != 0.0;
    }
};

const RealFloatD_float = opaque {
    pub const c_name = "struct B_RealFloatD_float";

    pub fn __add__(_: ?*RealFloatD_float, a: *Float, b: *Float) callconv(.c) *Float {
        return Float.box(a.val + b.val);
    }

    pub fn __zero__(_: ?*RealFloatD_float) callconv(.c) *Float {
        return Float.box(0.0);
    }

    pub fn __fromatom__(_: ?*RealFloatD_float, a: ?*Atom) callconv(.c) *Float {
        return Float.box(Float.new(a));
    }

    pub fn __complex__(_: ?*RealFloatD_float, a: *Float) callconv(.c) *Complex {
        return Complex.box(a.val, 0.0);
    }

    pub fn __mul__(_: ?*RealFloatD_float, a: *Float, b: *Float) callconv(.c) *Float {
        return Float.box(a.val * b.val);
    }

    pub fn __pow__(_: ?*RealFloatD_float, a: *Float, b: *Float) callconv(.c) *Float {
        if (b.val < 0)
            common.raiseValueError(str_format.format("int.__pow__: negative exponent %f ", &.{.of(b.val)}));
        return Float.box(c.exp(b.val * c.log(a.val)));
    }

    pub fn __neg__(_: ?*RealFloatD_float, a: *Float) callconv(.c) *Float {
        return Float.box(-a.val);
    }

    pub fn __pos__(_: ?*RealFloatD_float, a: *Float) callconv(.c) *Float {
        return a;
    }

    pub fn real(_: ?*RealFloatD_float, a: *Float, wit: *common.Real) callconv(.c) Word {
        return wit.fromatom(a);
    }

    pub fn imag(_: ?*RealFloatD_float, _: *Float, _: *common.Real) callconv(.c) Word {
        return Float.box(0.0);
    }

    pub fn __abs__(_: ?*RealFloatD_float, a: *Float, wit: *common.Real) callconv(.c) Word {
        return wit.fromatom(Float.box(@abs(a.val)));
    }

    pub fn conjugate(_: ?*RealFloatD_float, a: *Float) callconv(.c) *Float {
        return a;
    }

    pub fn __float__(_: ?*RealFloatD_float, x: *Float) callconv(.c) f64 {
        return x.val;
    }

    pub fn __trunc__(_: ?*RealFloatD_float, x: *Float, wit: *common.Integral) callconv(.c) Word {
        return wit.fromatom(int.boxed(toInt(@trunc(x.val))));
    }

    pub fn __floor__(_: ?*RealFloatD_float, x: *Float, wit: *common.Integral) callconv(.c) Word {
        return wit.fromatom(int.boxed(toInt(@floor(x.val))));
    }

    pub fn __ceil__(_: ?*RealFloatD_float, x: *Float, wit: *common.Integral) callconv(.c) Word {
        return wit.fromatom(int.boxed(toInt(@ceil(x.val))));
    }

    pub fn __round__(_: ?*RealFloatD_float, x: *Float, ndigits: ?*common.Int) callconv(.c) *Float {
        const p = if (ndigits) |n| @as(f64, @floatFromInt(n.val)) else 0.0;
        const p10 = c.pow(10.0, p);
        return Float.box(@round(x.val * p10) / p10);
    }

    // x as an i64, the nearest one if x is out of range and 0 if it is NaN,
    // where a conversion in C is undefined
    fn toInt(x: f64) i64 {
        return std.math.lossyCast(i64, x);
    }
};

const MinusD_RealFloatD_float = opaque {
    pub const c_name = "struct B_MinusD_RealFloatD_float";

    pub fn __sub__(_: ?*MinusD_RealFloatD_float, a: *Float, b: *Float) callconv(.c) *Float {
        return Float.box(a.val - b.val);
    }
};

const DivD_float = opaque {
    pub const c_name = "struct B_DivD_float";

    pub fn __truediv__(_: ?*DivD_float, a: *Float, b: *Float) callconv(.c) *Float {
        return Float.box(a.val / b.val);
    }
};

// Ord gives ne, le, gt and ge from these two
const OrdD_float = opaque {
    pub const c_name = "struct B_OrdD_float";

    pub fn __eq__(_: ?*OrdD_float, a: *Float, b: *Float) callconv(.c) bool {
        return a.val == b.val;
    }

    pub fn __lt__(_: ?*OrdD_float, a: *Float, b: *Float) callconv(.c) bool {
        return a.val < b.val;
    }
};

// The bytes of the value, with -0.0 as 0.0 since the two are equal
const HashableD_float = opaque {
    pub const c_name = "struct B_HashableD_float";

    pub fn hash(_: ?*HashableD_float, a: *Float, h: *common.Hasher) callconv(.c) ?*NoneType {
        const v: f64 = if (a.val == 0.0) 0.0 else a.val;
        h.wyhash.update(std.mem.asBytes(&v));
        return null;
    }
};

// What this file uses of C
pub const c = struct {
    pub extern var B_floatG_methods: Class;
    pub extern var B_bigintG_methods: Class;
    pub extern var B_boolG_methods: Class;
    pub extern var B_strG_methods: Class;
    pub extern var B_ValueErrorG_methods: Class;

    pub extern fn actStrCopyTo(dst: [*]u8, s: *Str) void;
    pub extern fn strtod(s: [*:0]const u8, end: *[*:0]u8) f64;
    pub extern fn malloc(size: usize) ?*anyopaque;
    pub extern fn free(p: ?*anyopaque) void;
    pub extern fn pow(x: f64, y: f64) f64;
    pub extern fn exp(x: f64) f64;
    pub extern fn log(x: f64) f64;
    pub extern fn @"$val_serialize"(class_id: c_int, val: *anyopaque, state: *State) void;
    pub extern fn @"$val_deserialize"(state: *State) Word;
};

// What this file exports
pub const c_exports = .{
    .{ "B_floatG_new", &Float.new },
    .{ "B_floatD_", Float },
    .{ "B_float_str", &Float.text },
    .{ "B_float_repr", &Float.text },
    .{ "B_ShowD_floatD_", ShowD_float },
    .{ "B_BoolD_floatD_", BoolD_float },
    .{ "B_RealFloatD_floatD_", RealFloatD_float },
    .{ "B_MinusD_RealFloatD_floatD_", MinusD_RealFloatD_float },
    .{ "B_DivD_floatD_", DivD_float },
    .{ "B_OrdD_floatD_", OrdD_float },
    .{ "B_HashableD_floatD_", HashableD_float },
};

comptime {
    common.exportAll(@This());
}
