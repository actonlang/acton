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
// and x_DIV, x_FLOORDIV and x_MOD, which generated C inlines, the
// declarations of what this file exports, and checks of the C layouts this
// file mirrors.
//
// T is the Acton type as a Zig int type, S the type its box and the C
// functions hold it in (u8 for u1). Arithmetic is done in T, so it wraps at
// the width of the type with no masking.
//
// A raise longjmps out of the Zig frames that called it. Zig knows nothing of
// that, so no defer or errdefer may wait in a function that can raise.

const std = @import("std");
const str = @import("str.zig");

const IntType = struct {
    T: type,
    // In Acton and in the names of its C functions
    name: [:0]const u8,
    // Its class id in registration.h
    serial_id: c_int,
};

const types = [_]IntType{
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

// The ints from small_min to small_max share static boxes. int.h has the
// same bounds.
const small_min = -5;
const small_max = 256;

const Class = opaque {};
const Exception = opaque {};

// struct B_<name> in int.h, which holds its value in S
fn Box(comptime S: type) type {
    return extern struct {
        class: *Class,
        val: S,
    };
}

const Int = Box(i64);

// The C structs below are mirrored here; int.h checks their layouts.

// struct B_tuple in tuple.h, whose components follow size
const Tuple = extern struct {
    class: *Class,
    size: c_int,
    components: [0]*anyopaque,
};

// struct B_bigint in bigint.h, whose val is a zz_struct of bsdnt
const Bigint = extern struct {
    class: *Class,
    val: extern struct {
        n: [*]u64,
        size: i64,
        alloc: i64,
    },
};

// struct B_hasher in hasher.h
const Hasher = extern struct {
    class: *Class,
    wyhash: *std.hash.Wyhash,
};

// struct B_complex in complx.h, whose val is a complex double
const Complex = extern struct {
    class: *Class,
    re: f64,
    im: f64,
};

// struct B_ZeroDivisionError and struct B_ValueError in __builtin__.h
const ExceptionObject = extern struct {
    class: *Class,
    // A B_str
    error_message: *anyopaque,
    // _Atomic(B_value) in C
    exception_show: ?*anyopaque,
};

// The start of the method table of a witness of Real or Integral, as struct
// B_RealG_class and struct B_IntegralG_class in __builtin__.h start
const ProtocolClass = extern struct {
    name: ?[*:0]u8,
    // $GCdescr, a GC_word in C
    GCdescr: usize,
    class_id: c_int,
    superclass: ?*anyopaque,
    // __init__, __serialize__, __deserialize__, __add__, __iadd__, __zero__,
    // __mul__ and __imul__
    before: [8]?*const anyopaque,
    __fromatom__: *const fn (*Witness, *anyopaque) callconv(.c) *anyopaque,
};

const Witness = extern struct {
    class: *const ProtocolClass,
};

// The start of acton__allocator_t in rts/common.h
const Allocator = extern struct {
    malloc_cleared: *const fn (usize) callconv(.c) ?*anyopaque,
    malloc: *const fn (usize) callconv(.c) ?*anyopaque,
    malloc_atomic: *const fn (usize) callconv(.c) ?*anyopaque,
};

extern var acton__allocator: Allocator;
extern var B_tupleG_methods: Class;
extern var B_intG_methods: Class;
extern var B_complexG_methods: Class;
extern var B_ZeroDivisionErrorG_methods: Class;
extern var B_ShowD_BaseExceptionG_instance: Class;

extern fn @"$RAISE"(e: *Exception) noreturn;
extern fn acton_malloc(size: usize) ?*anyopaque;
extern fn toB_float(x: f64) *anyopaque;
extern fn B_bigintG_new(a: *anyopaque, base: ?*anyopaque) *Bigint;
extern fn B_ValueErrorG_new(message: *anyopaque) *ExceptionObject;
extern fn get_str(n: *anyopaque) [*:0]const u8;
extern fn @"$val_serialize"(class_id: c_int, val: *const anyopaque, state: *anyopaque) void;
extern fn @"$val_deserialize"(state: *anyopaque) usize;

// $NEWTUPLE in tuple.h makes tuples the same way, with acton_new and
// GC_I_NORMAL: from acton_malloc, with class stored before any other field.
// Keep the two in step
fn tuple2(a: *anyopaque, b: *anyopaque) *Tuple {
    const t: *Tuple = @ptrCast(@alignCast(acton_malloc(@sizeOf(Tuple) + 2 * @sizeOf(*anyopaque)).?));
    t.class = &B_tupleG_methods;
    t.size = 2;
    const components: [*]*anyopaque = &t.components;
    components[0] = a;
    components[1] = b;
    return t;
}

// toB_complex in complex.c makes complex boxes the same way, with acton_new
// and GC_I_PTRFREE: from malloc_atomic of the allocator, with class stored
// before any other field. Keep the two in step
fn complex(x: f64) *Complex {
    const c: *Complex = @ptrCast(@alignCast(acton__allocator.malloc_atomic(@sizeOf(Complex)).?));
    c.class = &B_complexG_methods;
    c.re = x;
    c.im = 0;
    return c;
}

fn fromatom(wit: *Witness, a: *anyopaque) *anyopaque {
    return wit.class.__fromatom__(wit, a);
}

// Raises ValueError with a message of the ASCII parts, as RAISE in common.h
// raises it
fn raiseValueError(parts: []const []const u8) noreturn {
    const e = B_ValueErrorG_new(str.asciiStr(parts));
    // No write barrier: e is new and the witness is static (rts/wbar.h)
    @atomicStore(?*anyopaque, &e.exception_show, &B_ShowD_BaseExceptionG_instance, .seq_cst);
    @"$RAISE"(@ptrCast(e));
}

// The shared boxes of the ints from small_min to small_max, which toB_int
// and box return and nothing writes
export const B_int_small: [small_max - small_min + 1]Int = blk: {
    var t: [small_max - small_min + 1]Int = undefined;
    for (&t, 0..) |*b, i| b.* = .{ .class = &B_intG_methods, .val = @as(i64, i) + small_min };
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

fn Fixed(comptime t: IntType) type {
    const T = t.T;
    const name = t.name;
    const S = Storage(T);
    const signed = isSigned(T);
    const bits = @bitSizeOf(T);
    const B = Box(S);
    const class = @extern(*Class, .{ .name = "B_" ++ name ++ "G_methods" });

    return struct {
        // B_<name>_truediv_zero_error and the others, as STATIC_EXCEPTION in
        // exceptions.h makes them
        const Errors = struct {
            var truediv_message = str.staticStr(name ++ " truediv: division by zero");
            var floordiv_message = str.staticStr(name ++ " floordiv: division by zero");
            var mod_message = str.staticStr(name ++ " mod: division by zero");
            var truediv: ExceptionObject = .{
                .class = &B_ZeroDivisionErrorG_methods,
                .error_message = &truediv_message,
                .exception_show = &B_ShowD_BaseExceptionG_instance,
            };
            var floordiv: ExceptionObject = .{
                .class = &B_ZeroDivisionErrorG_methods,
                .error_message = &floordiv_message,
                .exception_show = &B_ShowD_BaseExceptionG_instance,
            };
            var mod: ExceptionObject = .{
                .class = &B_ZeroDivisionErrorG_methods,
                .error_message = &mod_message,
                .exception_show = &B_ShowD_BaseExceptionG_instance,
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
            const b: *B = @ptrCast(@alignCast(acton__allocator.malloc_atomic(@sizeOf(B)).?));
            b.class = class;
            b.val = x;
            return b;
        }

        // x // y and x % y truncate like C. MIN // -1 wraps to MIN and
        // MIN % -1 is 0, where the division would overflow.
        fn floordiv(x: T, y: T) T {
            if (y == 0) @"$RAISE"(@ptrCast(&Errors.floordiv));
            if (signed and y == -1) return 0 -% x;
            return @divTrunc(x, y);
        }

        fn mod(x: T, y: T) T {
            if (y == 0) @"$RAISE"(@ptrCast(&Errors.mod));
            if (signed and y == -1) return 0;
            return @rem(x, y);
        }

        // B_<name>G_new: the atom a, read in base, as a T. ValueError if it
        // is out of range.
        fn new(a: *anyopaque, base: ?*anyopaque) callconv(.c) S {
            const b = B_bigintG_new(a, base);
            const n: u64 = if (b.val.size == 0) 0 else b.val.n[0];
            if (b.val.size == 0 or b.val.size == 1) {
                if (n <= std.math.maxInt(T)) return @intCast(n);
            } else if (signed and b.val.size == -1) {
                if (n <= @abs(@as(i128, std.math.minInt(T)))) return @intCast(-@as(i128, n));
            }
            raiseValueError(&.{ name ++ "(): value ", std.mem.span(get_str(&b.val)), " out of range for type " ++ name });
        }

        // B_<name>_str and B_<name>_repr, which are the same
        fn text(x: *B) callconv(.c) *anyopaque {
            // int's minimum and u64's maximum have 20 chars
            var buf: [20]u8 = undefined;
            return str.asciiStr(&.{std.fmt.bufPrint(&buf, "{d}", .{v(x)}) catch unreachable});
        }

        // B_<name>D_: the methods of the class
        const Methods = struct {
            // Returns None, which is NULL. TODO: Move construction out of
            // __init__ in the constructor redesign. The shared int boxes
            // rely on that change to remain immutable.
            pub fn __init__(self: *B, a: *anyopaque, base: ?*anyopaque) callconv(.c) ?*anyopaque {
                self.val = new(a, base);
                return null;
            }

            pub fn __serialize__(self: *B, state: *anyopaque) callconv(.c) void {
                @"$val_serialize"(t.serial_id, &self.val, state);
            }

            // The value comes back in the low bits of a word
            pub fn __deserialize__(_: ?*B, state: *anyopaque) callconv(.c) *B {
                const w: @Int(.unsigned, @bitSizeOf(S)) = @truncate(@"$val_deserialize"(state));
                return box(@truncate(@as(S, @bitCast(w))));
            }
        };

        // B_ShowD_<name>
        const Show = struct {
            pub fn __str__(_: ?*anyopaque, x: *B) callconv(.c) *anyopaque {
                return text(x);
            }

            pub fn __repr__(_: ?*anyopaque, x: *B) callconv(.c) *anyopaque {
                return text(x);
            }
        };

        // B_BoolD_<name>, as B_<name>_bool in int.h
        const Bool = struct {
            pub fn __bool__(_: ?*anyopaque, x: *B) callconv(.c) bool {
                return x.val != 0;
            }
        };

        // Exported as <name>_pow, which generated code calls for **
        fn powExport(a: S, e: S) callconv(.c) S {
            return pow(T, name, @truncate(a), @truncate(e));
        }

        // B_IntegralD_<name>
        const Integral = struct {
            pub fn __add__(_: ?*anyopaque, a: *B, b: *B) callconv(.c) *B {
                return box(v(a) +% v(b));
            }

            pub fn __zero__(_: ?*anyopaque) callconv(.c) *B {
                return box(0);
            }

            pub fn __mul__(_: ?*anyopaque, a: *B, b: *B) callconv(.c) *B {
                return box(v(a) *% v(b));
            }

            pub fn __fromatom__(_: ?*anyopaque, a: *anyopaque) callconv(.c) *B {
                return box(@truncate(new(a, null)));
            }

            pub fn __complex__(_: ?*anyopaque, a: *B) callconv(.c) *anyopaque {
                return complex(@floatFromInt(v(a)));
            }

            pub fn __pow__(_: ?*anyopaque, a: *B, b: *B) callconv(.c) *B {
                return box(pow(T, name, v(a), v(b)));
            }

            pub fn __neg__(_: ?*anyopaque, a: *B) callconv(.c) *B {
                return box(0 -% v(a));
            }

            pub fn __pos__(_: ?*anyopaque, a: *B) callconv(.c) *B {
                return a;
            }

            pub fn real(_: ?*anyopaque, a: *B, wit: *Witness) callconv(.c) *anyopaque {
                return fromatom(wit, a);
            }

            pub fn imag(_: ?*anyopaque, _: *B, wit: *Witness) callconv(.c) *anyopaque {
                return fromatom(wit, box(0));
            }

            // abs(MIN) wraps to MIN
            pub fn __abs__(_: ?*anyopaque, a: *B, wit: *Witness) callconv(.c) *anyopaque {
                return fromatom(wit, box(@bitCast(@abs(v(a)))));
            }

            pub fn conjugate(_: ?*anyopaque, a: *B) callconv(.c) *B {
                return a;
            }

            pub fn __float__(_: ?*anyopaque, a: *B) callconv(.c) f64 {
                return @floatFromInt(v(a));
            }

            pub fn __trunc__(_: ?*anyopaque, a: *B, wit: *Witness) callconv(.c) *anyopaque {
                return fromatom(wit, a);
            }

            pub fn __floor__(_: ?*anyopaque, a: *B, wit: *Witness) callconv(.c) *anyopaque {
                return fromatom(wit, a);
            }

            pub fn __ceil__(_: ?*anyopaque, a: *B, wit: *Witness) callconv(.c) *anyopaque {
                return fromatom(wit, a);
            }

            // Rounds to a multiple of 10^-ndigits, a half towards zero, on
            // the magnitude, so that MIN has no negation to overflow. A
            // result out of range wraps.
            pub fn __round__(_: ?*anyopaque, a: *B, ndigits: ?*Int) callconv(.c) *B {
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

            pub fn numerator(_: ?*anyopaque, a: *B, wit: *Witness) callconv(.c) *anyopaque {
                return fromatom(wit, a);
            }

            pub fn denominator(_: ?*anyopaque, _: *B, wit: *Witness) callconv(.c) *anyopaque {
                return fromatom(wit, box(1));
            }

            // u64 values of 2^63 and up wrap to negative ints
            pub fn __int__(_: ?*anyopaque, a: *B) callconv(.c) i64 {
                return @truncate(@as(i128, v(a)));
            }

            pub fn __index__(_: ?*anyopaque, a: *B) callconv(.c) i64 {
                return @truncate(@as(i128, v(a)));
            }

            pub fn __divmod__(_: ?*anyopaque, a: *B, b: *B) callconv(.c) *Tuple {
                return tuple2(box(floordiv(v(a), v(b))), box(mod(v(a), v(b))));
            }

            pub fn __floordiv__(_: ?*anyopaque, a: *B, b: *B) callconv(.c) *B {
                return box(floordiv(v(a), v(b)));
            }

            pub fn __mod__(_: ?*anyopaque, a: *B, b: *B) callconv(.c) *B {
                return box(mod(v(a), v(b)));
            }

            // A count of the width or more, or below 0, shifts every bit out
            pub fn __lshift__(_: ?*anyopaque, a: *B, n: i64) callconv(.c) *B {
                if (n < 0 or n >= bits) return box(0);
                return box(v(a) << @intCast(n));
            }

            pub fn __rshift__(_: ?*anyopaque, a: *B, n: i64) callconv(.c) *B {
                const x = v(a);
                if (n < 0 or n >= bits) return box(if (signed and x < 0) -1 else 0);
                return box(x >> @intCast(n));
            }

            pub fn __invert__(_: ?*anyopaque, a: *B) callconv(.c) *B {
                return box(~v(a));
            }
        };

        // B_LogicalD_IntegralD_<name>
        const Logical = struct {
            pub fn __and__(_: ?*anyopaque, a: *B, b: *B) callconv(.c) *B {
                return box(v(a) & v(b));
            }

            pub fn __or__(_: ?*anyopaque, a: *B, b: *B) callconv(.c) *B {
                return box(v(a) | v(b));
            }

            pub fn __xor__(_: ?*anyopaque, a: *B, b: *B) callconv(.c) *B {
                return box(v(a) ^ v(b));
            }
        };

        // B_MinusD_IntegralD_<name>
        const Minus = struct {
            pub fn __sub__(_: ?*anyopaque, a: *B, b: *B) callconv(.c) *B {
                return box(v(a) -% v(b));
            }
        };

        // B_DivD_<name>
        const Div = struct {
            pub fn __truediv__(_: ?*anyopaque, a: *B, b: *B) callconv(.c) *anyopaque {
                if (v(b) == 0) @"$RAISE"(@ptrCast(&Errors.truediv));
                const x: f64 = @floatFromInt(v(a));
                const y: f64 = @floatFromInt(v(b));
                return toB_float(x / y);
            }
        };

        // B_OrdD_<name>. Ord gives ne, le, gt and ge from these two.
        const Ord = struct {
            pub fn __eq__(_: ?*anyopaque, a: *B, b: *B) callconv(.c) bool {
                return v(a) == v(b);
            }

            pub fn __lt__(_: ?*anyopaque, a: *B, b: *B) callconv(.c) bool {
                return v(a) < v(b);
            }
        };

        // B_HashableD_<name>: the bytes of the value as S
        const Hashable = struct {
            pub fn hash(_: ?*anyopaque, a: *B, h: *Hasher) callconv(.c) ?*anyopaque {
                h.wyhash.update(std.mem.asBytes(&a.val));
                return null;
            }
        };

        fn exportAll() void {
            exportStruct(Integral, "B_IntegralD_" ++ name ++ "D_");
            exportStruct(Logical, "B_LogicalD_IntegralD_" ++ name ++ "D_");
            exportStruct(Minus, "B_MinusD_IntegralD_" ++ name ++ "D_");
            exportStruct(Div, "B_DivD_" ++ name ++ "D_");
            exportStruct(Ord, "B_OrdD_" ++ name ++ "D_");
            exportStruct(Hashable, "B_HashableD_" ++ name ++ "D_");
            exportStruct(Methods, "B_" ++ name ++ "D_");
            exportStruct(Show, "B_ShowD_" ++ name ++ "D_");
            exportStruct(Bool, "B_BoolD_" ++ name ++ "D_");
            @export(&new, .{ .name = "B_" ++ name ++ "G_new" });
            @export(&text, .{ .name = "B_" ++ name ++ "_str" });
            @export(&text, .{ .name = "B_" ++ name ++ "_repr" });
            @export(&powExport, .{ .name = name ++ "_pow" });
            @export(&Errors.truediv, .{ .name = "B_" ++ name ++ "_truediv_zero_error" });
            @export(&Errors.floordiv, .{ .name = "B_" ++ name ++ "_floordiv_zero_error" });
            @export(&Errors.mod, .{ .name = "B_" ++ name ++ "_mod_zero_error" });
        }
    };
}

// The box of x, an i64 or one of the other types
pub inline fn boxed(x: anytype) *anyopaque {
    inline for (types) |t| if (t.T == @TypeOf(x)) return Fixed(t).box(x);
    comptime unreachable;
}

// Exports every pub fn of methods by its name after prefix
fn exportStruct(comptime methods: type, comptime prefix: []const u8) void {
    for (@typeInfo(methods).@"struct".decl_names) |n|
        @export(&@field(methods, n), .{ .name = prefix ++ n });
}

comptime {
    for (types) |t| Fixed(t).exportAll();
}
