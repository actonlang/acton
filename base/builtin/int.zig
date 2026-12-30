// The fixed-width int types int, i32, i16, i8, u64, u32, u16, u8 and u1,
// written once for every type: their constructors, __init__, serialization,
// str and repr, the protocol witness methods, x_pow, their ZeroDivisionErrors
// and the shared boxes of the small ints. Generic code calls the witness
// methods; concrete code does the arithmetic inline and calls x_pow and the
// x_DIV, x_FLOORDIV and x_MOD functions of int.h, which give the same results.
// Two cases differ: a shift by the width or more, or by a negative count, is
// undefined inline, and int() of a u64 of 2^63 and up raises ValueError
// inline where __int__ and __index__ wrap.
//
// int.h is what C sees of these types: the box structs, the box functions
// and x_DIV, x_FLOORDIV and x_MOD, which generated C inlines, and the
// declarations of what this file exports. ../c_checks.zig checks them, and
// the C structs that this file mirrors, against the Zig code.
//
// T is the Acton type as a Zig int type, S the type its box and the C
// functions hold it in (u8 for u1). Arithmetic is done in T, so it wraps at
// the width of the type with no masking.
//
// A raise longjmps out of the Zig frames that called it. Zig knows nothing of
// that, so no defer or errdefer may wait in a function that can raise.

const std = @import("std");
const common = @import("common.zig");
const str = @import("str.zig");
const Float = @import("float.zig").Float;
const Complex = @import("complex.zig").Complex;
const Bigint = @import("bigint.zig").Bigint;

const IntType = struct {
    T: type,
    // In Acton and in the names of its C functions
    name: [:0]const u8,
    // Its class id in registration.h
    serial_id: c_int,
};

pub const types = [_]IntType{
    .{ .T = i64, .name = "int", .serial_id = 2 },
    .{ .T = i32, .name = "i32", .serial_id = 56 },
    .{ .T = i16, .name = "i16", .serial_id = 55 },
    .{ .T = i8, .name = "i8", .serial_id = 54 },
    .{ .T = u64, .name = "u64", .serial_id = 62 },
    .{ .T = u32, .name = "u32", .serial_id = 61 },
    .{ .T = u16, .name = "u16", .serial_id = 60 },
    .{ .T = u8, .name = "u8", .serial_id = 59 },
    .{ .T = u1, .name = "u1", .serial_id = 58 },
};

fn Storage(comptime T: type) type {
    const info = @typeInfo(T).int;
    return @Int(info.signedness, @max(8, std.math.ceilPowerOfTwo(u16, info.bits) catch unreachable));
}

fn isSigned(comptime T: type) bool {
    return @typeInfo(T).int.signedness == .signed;
}

// The class ids of registration.h, INT_ID and the others
pub const c_values = blk: {
    var list: [types.len]struct { []const u8, c_int } = undefined;
    for (types, &list) |t, *v| v.* = .{ classIdName(t.name), t.serial_id };
    break :blk list;
};

fn classIdName(comptime name: []const u8) []const u8 {
    var id: [name.len]u8 = undefined;
    _ = std.ascii.upperString(&id, name);
    return id ++ "_ID";
}

// The ints from small_min to small_max share static boxes. int.h has the
// same bounds.
const small_min = -5;
const small_max = 256;

const Class = opaque {};
const Exception = common.Opaque("struct B_BaseException");
const Atom = common.Opaque("struct B_atom");
const NoneType = common.Opaque("struct B_NoneType");
const Str = common.Opaque("struct B_str");
const State = common.Opaque("struct $Serial$state");

const Int = Fixed(types[0]);

// struct B_tuple in tuple.h, whose components follow size
const Tuple = extern struct {
    class: *Class,
    size: c_int,
    components: [0]*anyopaque,

    pub const c_name = "struct B_tuple";
};

// struct B_ValueError and struct B_ZeroDivisionError in __builtin__.h. A
// static one is a var, as common.Exception says.
const ExceptionObject = extern struct {
    class: *Class,
    // A B_str
    error_message: *const anyopaque,
    // _Atomic(B_value) in C
    exception_show: ?*anyopaque,

    pub const c_name = .{ "struct B_ValueError", "struct B_ZeroDivisionError" };
    pub const c_fields = .{ .exception_show = "_exception_show" };
};

// The start of acton__allocator_t in rts/common.h
const Allocator = extern struct {
    malloc_cleared: *const fn (usize) callconv(.c) ?*anyopaque,
    malloc: *const fn (usize) callconv(.c) ?*anyopaque,
    malloc_atomic: *const fn (usize) callconv(.c) ?*anyopaque,

    pub const c_start = "acton__allocator_t";
};

// What this file uses of C
pub const c = struct {
    pub extern var acton__allocator: Allocator;
    pub extern var B_tupleG_methods: Class;
    pub extern var B_intG_methods: Class;
    pub extern var B_ZeroDivisionErrorG_methods: Class;
    pub extern var B_ShowD_BaseExceptionG_instance: Class;

    pub extern fn @"$RAISE"(e: *Exception) noreturn;
    pub extern fn acton_malloc(size: usize) ?*anyopaque;
    pub extern fn @"$val_serialize"(class_id: c_int, val: *anyopaque, state: *State) void;
    pub extern fn @"$val_deserialize"(state: *State) ?*anyopaque;
};

// $NEWTUPLE in tuple.h makes tuples the same way, with acton_new and
// GC_I_NORMAL: from acton_malloc, with class stored before any other field.
// Keep the two in step
fn tuple2(a: *anyopaque, b: *anyopaque) *Tuple {
    const t: *Tuple = @ptrCast(@alignCast(c.acton_malloc(@sizeOf(Tuple) + 2 * @sizeOf(*anyopaque)).?));
    t.class = &c.B_tupleG_methods;
    t.size = 2;
    const components: [*]*anyopaque = &t.components;
    components[0] = a;
    components[1] = b;
    return t;
}

// Raises ValueError with a message of the ASCII parts
fn raiseValueError(parts: []const []const u8) noreturn {
    common.raiseValueError(@ptrCast(str.asciiStr(parts)));
}

// The shared boxes of the ints from small_min to small_max, which toB_int
// and box return and nothing writes
const B_int_small: [small_max - small_min + 1]Int = blk: {
    var t: [small_max - small_min + 1]Int = undefined;
    for (&t, 0..) |*b, i| b.* = .{ .class = &c.B_intG_methods, .val = @as(i64, i) + small_min };
    break :blk t;
};

// 10^0 to 10^19, the powers of ten that fit in a u64
const pow10: [20]u64 = blk: {
    var t: [20]u64 = undefined;
    t[0] = 1;
    for (1..20) |i| t[i] = t[i - 1] * 10;
    break :blk t;
};

// Wraps like the other operators; raises ValueError for a negative exponent
fn pow(comptime T: type, comptime name: [:0]const u8, a: T, e: T) T {
    if (isSigned(T) and e < 0) {
        var buf: [20]u8 = undefined;
        raiseValueError(&.{ name ++ ".__pow__: negative exponent ", std.fmt.bufPrint(&buf, "{d}", .{e}) catch unreachable });
    }
    var r: T = 1;
    var b = a;
    var k: u64 = @intCast(e);
    while (k != 0) : (k >>= 1) {
        if (k & 1 != 0) r *%= b;
        b *%= b;
    }
    return r;
}

// struct B_<name> in int.h, which holds its value in S, and the witnesses of
// the type
fn Fixed(comptime t: IntType) type {
    const T = t.T;
    const name = t.name;
    const S = Storage(T);
    const signed = isSigned(T);
    const bits = @bitSizeOf(T);
    const class = @extern(*Class, .{ .name = "B_" ++ name ++ "G_methods" });

    return extern struct {
        class: *Class,
        val: S,

        pub const c_name = "struct B_" ++ name;
        const B = @This();

        // B_<name>_truediv_zero_error and the others, as STATIC_EXCEPTION in
        // exceptions.h makes them
        const Errors = struct {
            const truediv_message = str.staticStr(name ++ " truediv: division by zero");
            const floordiv_message = str.staticStr(name ++ " floordiv: division by zero");
            const mod_message = str.staticStr(name ++ " mod: division by zero");
            var truediv: ExceptionObject = .{
                .class = &c.B_ZeroDivisionErrorG_methods,
                .error_message = &truediv_message,
                .exception_show = &c.B_ShowD_BaseExceptionG_instance,
            };
            var floordiv: ExceptionObject = .{
                .class = &c.B_ZeroDivisionErrorG_methods,
                .error_message = &floordiv_message,
                .exception_show = &c.B_ShowD_BaseExceptionG_instance,
            };
            var mod: ExceptionObject = .{
                .class = &c.B_ZeroDivisionErrorG_methods,
                .error_message = &mod_message,
                .exception_show = &c.B_ShowD_BaseExceptionG_instance,
            };
        };

        inline fn v(x: *B) T {
            return @truncate(x.val);
        }

        // toB_<name> in int.h makes boxes the same way, with acton_new and
        // GC_I_PTRFREE: from malloc_atomic of the allocator, with class
        // stored before any other field. Keep the two in step. toB_<name>
        // is static inline, which Zig cannot call, and acton_malloc_atomic
        // would not inline here as it does into C, so this calls the
        // allocator directly.
        inline fn box(x: T) *B {
            if (T == i64) {
                const i = @as(u64, @bitCast(x)) -% @as(u64, @bitCast(@as(i64, small_min)));
                if (i < B_int_small.len) return @constCast(&B_int_small[i]);
            }
            const b: *B = @ptrCast(@alignCast(c.acton__allocator.malloc_atomic(@sizeOf(B)).?));
            b.class = class;
            b.val = x;
            return b;
        }

        // x // y and x % y truncate like C. MIN // -1 wraps to MIN and
        // MIN % -1 is 0, where the division would overflow.
        fn floordiv(x: T, y: T) T {
            if (y == 0) c.@"$RAISE"(@ptrCast(&Errors.floordiv));
            if (signed and y == -1) return 0 -% x;
            return @divTrunc(x, y);
        }

        fn mod(x: T, y: T) T {
            if (y == 0) c.@"$RAISE"(@ptrCast(&Errors.mod));
            if (signed and y == -1) return 0;
            return @rem(x, y);
        }

        // The atom a, read in base, as a T. ValueError if it is out of range.
        fn new(a: *Atom, base: ?*Int) callconv(.c) S {
            const b = Bigint.new(a, @ptrCast(base));
            const n: u64 = if (b.val.size == 0) 0 else b.val.n.?[0];
            if (b.val.size == 0 or b.val.size == 1) {
                if (n <= std.math.maxInt(T)) return @intCast(n);
            } else if (signed and b.val.size == -1) {
                if (n <= @abs(@as(i128, std.math.minInt(T)))) return @intCast(-@as(i128, n));
            }
            raiseValueError(&.{ name ++ "(): value ", std.mem.span(b.val.getStr()), " out of range for type " ++ name });
        }

        // Returns None, which is NULL. TODO: Move construction out of
        // __init__ in the constructor redesign. The shared int boxes
        // rely on that change to remain immutable.
        pub fn __init__(self: *B, a: *Atom, base: ?*Int) callconv(.c) ?*NoneType {
            self.val = new(a, base);
            return null;
        }

        pub fn __serialize__(self: *B, state: *State) callconv(.c) void {
            c.@"$val_serialize"(t.serial_id, &self.val, state);
        }

        // The value comes back in the low bits of a word
        pub fn __deserialize__(_: ?*B, state: *State) callconv(.c) *B {
            const w: @Int(.unsigned, @bitSizeOf(S)) = @truncate(@intFromPtr(c.@"$val_deserialize"(state)));
            return box(@truncate(@as(S, @bitCast(w))));
        }

        // str and repr, which are the same
        fn text(x: *B) callconv(.c) *Str {
            // int's minimum and u64's maximum have 20 chars
            var buf: [20]u8 = undefined;
            return @ptrCast(str.asciiStr(&.{std.fmt.bufPrint(&buf, "{d}", .{v(x)}) catch unreachable}));
        }

        // Exported as <name>_pow, which generated code calls for **
        fn powExport(a: S, e: S) callconv(.c) S {
            return pow(T, name, @truncate(a), @truncate(e));
        }

        const ShowD = opaque {
            pub const c_name = "struct B_ShowD_" ++ name;

            pub fn __str__(_: ?*ShowD, x: *B) callconv(.c) *Str {
                return x.text();
            }

            pub fn __repr__(_: ?*ShowD, x: *B) callconv(.c) *Str {
                return x.text();
            }
        };

        // As B_<name>_bool in int.h
        const BoolD = opaque {
            pub const c_name = "struct B_BoolD_" ++ name;

            pub fn __bool__(_: ?*BoolD, x: *B) callconv(.c) bool {
                return x.val != 0;
            }
        };

        const IntegralD = opaque {
            pub const c_name = "struct B_IntegralD_" ++ name;

            pub fn __add__(_: ?*IntegralD, a: *B, b: *B) callconv(.c) *B {
                return box(v(a) +% v(b));
            }

            pub fn __zero__(_: ?*IntegralD) callconv(.c) *B {
                return box(0);
            }

            pub fn __mul__(_: ?*IntegralD, a: *B, b: *B) callconv(.c) *B {
                return box(v(a) *% v(b));
            }

            pub fn __fromatom__(_: ?*IntegralD, a: *Atom) callconv(.c) *B {
                return box(@truncate(new(a, null)));
            }

            pub fn __complex__(_: ?*IntegralD, a: *B) callconv(.c) *Complex {
                return Complex.box(@floatFromInt(v(a)), 0.0);
            }

            pub fn __pow__(_: ?*IntegralD, a: *B, b: *B) callconv(.c) *B {
                return box(pow(T, name, v(a), v(b)));
            }

            pub fn __neg__(_: ?*IntegralD, a: *B) callconv(.c) *B {
                return box(0 -% v(a));
            }

            pub fn __pos__(_: ?*IntegralD, a: *B) callconv(.c) *B {
                return a;
            }

            pub fn real(_: ?*IntegralD, a: *B, wit: *common.Real) callconv(.c) common.Word {
                return wit.fromatom(a);
            }

            pub fn imag(_: ?*IntegralD, _: *B, wit: *common.Real) callconv(.c) common.Word {
                return wit.fromatom(box(0));
            }

            // abs(MIN) wraps to MIN
            pub fn __abs__(_: ?*IntegralD, a: *B, wit: *common.Real) callconv(.c) common.Word {
                return wit.fromatom(box(@bitCast(@abs(v(a)))));
            }

            pub fn conjugate(_: ?*IntegralD, a: *B) callconv(.c) *B {
                return a;
            }

            pub fn __float__(_: ?*IntegralD, a: *B) callconv(.c) f64 {
                return @floatFromInt(v(a));
            }

            pub fn __trunc__(_: ?*IntegralD, a: *B, wit: *common.Integral) callconv(.c) common.Word {
                return wit.fromatom(a);
            }

            pub fn __floor__(_: ?*IntegralD, a: *B, wit: *common.Integral) callconv(.c) common.Word {
                return wit.fromatom(a);
            }

            pub fn __ceil__(_: ?*IntegralD, a: *B, wit: *common.Integral) callconv(.c) common.Word {
                return wit.fromatom(a);
            }

            // Rounds to a multiple of 10^-ndigits, a half towards zero, on
            // the magnitude, so that MIN has no negation to overflow. A
            // result out of range wraps.
            pub fn __round__(_: ?*IntegralD, a: *B, ndigits: ?*Int) callconv(.c) *B {
                const nd = if (ndigits) |p| p.val else 0;
                if (nd >= 0) return a;
                // 10^20 > 2^64 > any magnitude
                if (nd < -19) return box(0);
                const x = v(a);
                const m: u64 = @abs(x);
                const p10 = pow10[@intCast(-nd)];
                var q = m / p10;
                if (@as(u128, m % p10) * 2 > p10) q += 1;
                const r: T = @bitCast(@as(@Int(.unsigned, bits), @truncate(@as(u128, q) * p10)));
                return box(if (signed and x < 0) 0 -% r else r);
            }

            pub fn numerator(_: ?*IntegralD, a: *B, wit: *common.Integral) callconv(.c) common.Word {
                return wit.fromatom(a);
            }

            pub fn denominator(_: ?*IntegralD, _: *B, wit: *common.Integral) callconv(.c) common.Word {
                return wit.fromatom(box(1));
            }

            // u64 values of 2^63 and up wrap to negative ints
            pub fn __int__(_: ?*IntegralD, a: *B) callconv(.c) i64 {
                return @truncate(@as(i128, v(a)));
            }

            pub fn __index__(_: ?*IntegralD, a: *B) callconv(.c) i64 {
                return @truncate(@as(i128, v(a)));
            }

            pub fn __divmod__(_: ?*IntegralD, a: *B, b: *B) callconv(.c) *Tuple {
                return tuple2(box(floordiv(v(a), v(b))), box(mod(v(a), v(b))));
            }

            pub fn __floordiv__(_: ?*IntegralD, a: *B, b: *B) callconv(.c) *B {
                return box(floordiv(v(a), v(b)));
            }

            pub fn __mod__(_: ?*IntegralD, a: *B, b: *B) callconv(.c) *B {
                return box(mod(v(a), v(b)));
            }

            // A count of the width or more, or below 0, shifts every bit out
            pub fn __lshift__(_: ?*IntegralD, a: *B, n: i64) callconv(.c) *B {
                if (n < 0 or n >= bits) return box(0);
                return box(v(a) << @intCast(n));
            }

            pub fn __rshift__(_: ?*IntegralD, a: *B, n: i64) callconv(.c) *B {
                const x = v(a);
                if (n < 0 or n >= bits) return box(if (signed and x < 0) -1 else 0);
                return box(x >> @intCast(n));
            }

            pub fn __invert__(_: ?*IntegralD, a: *B) callconv(.c) *B {
                return box(~v(a));
            }
        };

        const LogicalD_IntegralD = opaque {
            pub const c_name = "struct B_LogicalD_IntegralD_" ++ name;

            pub fn __and__(_: ?*LogicalD_IntegralD, a: *B, b: *B) callconv(.c) *B {
                return box(v(a) & v(b));
            }

            pub fn __or__(_: ?*LogicalD_IntegralD, a: *B, b: *B) callconv(.c) *B {
                return box(v(a) | v(b));
            }

            pub fn __xor__(_: ?*LogicalD_IntegralD, a: *B, b: *B) callconv(.c) *B {
                return box(v(a) ^ v(b));
            }
        };

        const MinusD_IntegralD = opaque {
            pub const c_name = "struct B_MinusD_IntegralD_" ++ name;

            pub fn __sub__(_: ?*MinusD_IntegralD, a: *B, b: *B) callconv(.c) *B {
                return box(v(a) -% v(b));
            }
        };

        const DivD = opaque {
            pub const c_name = "struct B_DivD_" ++ name;

            pub fn __truediv__(_: ?*DivD, a: *B, b: *B) callconv(.c) *Float {
                if (v(b) == 0) c.@"$RAISE"(@ptrCast(&Errors.truediv));
                const x: f64 = @floatFromInt(v(a));
                const y: f64 = @floatFromInt(v(b));
                return Float.box(x / y);
            }
        };

        // Ord gives ne, le, gt and ge from these two
        const OrdD = opaque {
            pub const c_name = "struct B_OrdD_" ++ name;

            pub fn __eq__(_: ?*OrdD, a: *B, b: *B) callconv(.c) bool {
                return v(a) == v(b);
            }

            pub fn __lt__(_: ?*OrdD, a: *B, b: *B) callconv(.c) bool {
                return v(a) < v(b);
            }
        };

        // The bytes of the value as S
        const HashableD = opaque {
            pub const c_name = "struct B_HashableD_" ++ name;

            pub fn hash(_: ?*HashableD, a: *B, h: *common.Hasher) callconv(.c) ?*NoneType {
                h.wyhash.update(std.mem.asBytes(&a.val));
                return null;
            }
        };

        pub const c_exports = .{
            .{ "B_" ++ name ++ "G_new", &new },
            .{ "B_" ++ name ++ "D_", B },
            .{ "B_" ++ name ++ "_str", &text },
            .{ "B_" ++ name ++ "_repr", &text },
            .{ name ++ "_pow", &powExport },
            .{ "B_" ++ name ++ "_truediv_zero_error", &Errors.truediv },
            .{ "B_" ++ name ++ "_floordiv_zero_error", &Errors.floordiv },
            .{ "B_" ++ name ++ "_mod_zero_error", &Errors.mod },
            .{ "B_ShowD_" ++ name ++ "D_", ShowD },
            .{ "B_BoolD_" ++ name ++ "D_", BoolD },
            .{ "B_IntegralD_" ++ name ++ "D_", IntegralD },
            .{ "B_LogicalD_IntegralD_" ++ name ++ "D_", LogicalD_IntegralD },
            .{ "B_MinusD_IntegralD_" ++ name ++ "D_", MinusD_IntegralD },
            .{ "B_DivD_" ++ name ++ "D_", DivD },
            .{ "B_OrdD_" ++ name ++ "D_", OrdD },
            .{ "B_HashableD_" ++ name ++ "D_", HashableD },
        };
    };
}

// The box of x, an i64 or one of the other types
pub inline fn boxed(x: anytype) *anyopaque {
    inline for (types) |t| if (t.T == @TypeOf(x)) return Fixed(t).box(x);
    comptime unreachable;
}

// The value in a, a box of the type T
pub inline fn value(comptime T: type, a: anytype) T {
    inline for (types) |t| if (t.T == T) return Fixed(t).v(@ptrCast(@alignCast(a)));
    comptime unreachable;
}

// The checked conversions of generated code between the ints of 64 bits and
// the types of fewer: x if it is in the range of type name, otherwise a
// ValueError

fn rangeError(x: anytype, name: [*:0]const u8) noreturn {
    var buf: [24]u8 = undefined;
    const n = std.mem.span(name);
    raiseValueError(&.{ n, "(): value ", std.fmt.bufPrint(&buf, "{d}", .{x}) catch unreachable, " out of range for type ", n });
}

fn checkedIntFromI64(x: i64, min: i64, max: i64, name: [*:0]const u8) callconv(.c) i64 {
    if (x < min or x > max) rangeError(x, name);
    return x;
}

fn checkedUintFromI64(x: i64, max: u64, name: [*:0]const u8) callconv(.c) u64 {
    if (x < 0 or @as(u64, @intCast(x)) > max) rangeError(x, name);
    return @intCast(x);
}

fn checkedIntFromU64(x: u64, max: i64, name: [*:0]const u8) callconv(.c) i64 {
    if (x > @as(u64, @bitCast(max))) rangeError(x, name);
    return @bitCast(x);
}

fn checkedUintFromU64(x: u64, max: u64, name: [*:0]const u8) callconv(.c) u64 {
    if (x > max) rangeError(x, name);
    return x;
}

// What this file exports
pub const c_exports = .{
    .{ "B_int_small", &B_int_small },
    .{ "$checked_int_from_i64", &checkedIntFromI64 },
    .{ "$checked_uint_from_i64", &checkedUintFromI64 },
    .{ "$checked_int_from_u64", &checkedIntFromU64 },
    .{ "$checked_uint_from_u64", &checkedUintFromU64 },
    blk: {
        var list: [types.len]type = undefined;
        for (types, &list) |t, *l| l.* = Fixed(t);
        break :blk list;
    },
};

comptime {
    common.exportAll(@This());
}
