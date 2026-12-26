// The type complex: its constructors, __init__, serialization, str and repr,
// the protocol witness methods and the functions that generated code calls
// for them, B_complex_add and the others.
//
// complx.h is what C sees of complex: the box struct, the box function and
// the declarations of what this file exports. ../c_checks.zig checks them
// against the Zig code.
//
// Each function computes what C computes for a complex double: + - and
// negation work on the parts, * / and the power call the functions that C
// calls, and a real number r becomes the complex number (r, 0).
//
// A raise longjmps out of the Zig frames that called it. Zig knows nothing of
// that, so no defer or errdefer may wait in a function that can raise.

const std = @import("std");
const common = @import("common.zig");
const float = @import("float.zig");

const Word = common.Word;
const Class = common.Class;
const Str = common.Str;
const State = common.State;
const Row = common.Row;
const Atom = common.Opaque("struct B_atom");
const NoneType = common.Opaque("struct B_NoneType");

// COMPLEX_ID in registration.h
const serial_id = 4;

pub const c_values = .{.{ "COMPLEX_ID", serial_id }};

// A complex double of C, the real part, then the imaginary part
pub const Value = extern struct {
    re: f64,
    im: f64,

    pub const c_type = "double _Complex";
};

// struct B_complex in complx.h
pub const Complex = extern struct {
    class: *Class,
    val: Value,

    pub const c_name = "struct B_complex";
};

// What this file uses of C
pub const c = struct {
    pub extern var B_complexG_methods: Class;
    pub extern var B_NotImplementedErrorG_methods: Class;
    pub extern var B_ZeroDivisionErrorG_methods: Class;

    pub extern fn cpow(a: Value, b: Value) Value;
    pub extern fn cabs(z: Value) f64;
    // From compiler_rt: what C calls for * and / of two complex doubles
    pub extern fn __muldc3(a: f64, b: f64, c: f64, d: f64) Value;
    pub extern fn __divdc3(a: f64, b: f64, c: f64, d: f64) Value;
    pub extern fn @"$add_header"(class_id: c_int, blob_size: i64, state: *State) *Row;
};

// toB_complex in complx.h makes boxes the same way, with acton_new and
// GC_I_PTRFREE. Keep the two in step. toB_complex is static inline, which
// Zig cannot call.
pub inline fn box(re: f64, im: f64) *Complex {
    return common.new(Complex{ .class = &c.B_complexG_methods, .val = .{ .re = re, .im = im } });
}

inline fn of(v: Value) *Complex {
    return box(v.re, v.im);
}

fn text(z: *Complex) *Str {
    return common.c.@"$FORMAT"("%f + %f*I", z.val.re, z.val.im);
}

fn isTrue(z: *Complex) bool {
    return z.val.re != 0.0 or z.val.im != 0.0;
}

// B_complex_<name>: what generated code calls for complex
const Functions = struct {
    pub fn add(a: *Complex, b: *Complex) callconv(.c) *Complex {
        return box(a.val.re + b.val.re, a.val.im + b.val.im);
    }

    pub fn zero() callconv(.c) *Complex {
        return box(0.0, 0.0);
    }

    pub fn complex(z: *Complex) callconv(.c) *Complex {
        return z;
    }

    pub fn mul(a: *Complex, b: *Complex) callconv(.c) *Complex {
        return of(c.__muldc3(a.val.re, a.val.im, b.val.re, b.val.im));
    }

    pub fn fromatom(_: ?*Atom) callconv(.c) *Complex {
        common.raise(&c.B_NotImplementedErrorG_methods, "__fromatom__ not implemented for complex");
    }

    pub fn pow(a: *Complex, b: *Complex) callconv(.c) *Complex {
        return of(c.cpow(a.val, b.val));
    }

    pub fn neg(z: *Complex) callconv(.c) *Complex {
        return box(-z.val.re, -z.val.im);
    }

    pub fn pos(z: *Complex) callconv(.c) *Complex {
        return z;
    }

    pub fn real(z: *Complex, wit: *common.Real) callconv(.c) Word {
        return wit.fromatom(float.box(z.val.re));
    }

    pub fn imag(z: *Complex, wit: *common.Real) callconv(.c) Word {
        return wit.fromatom(float.box(z.val.im));
    }

    pub fn abs(z: *Complex, wit: *common.Real) callconv(.c) Word {
        return wit.fromatom(float.box(c.cabs(z.val)));
    }

    pub fn conjugate(z: *Complex) callconv(.c) *Complex {
        return box(z.val.re, -z.val.im);
    }

    pub fn truediv(a: *Complex, b: *Complex) callconv(.c) *Complex {
        if (b.val.re == 0.0 and b.val.im == 0.0)
            common.raise(&c.B_ZeroDivisionErrorG_methods, "complex truediv: divisor is zero");
        return of(c.__divdc3(a.val.re, a.val.im, b.val.re, b.val.im));
    }

    pub fn sub(a: *Complex, b: *Complex) callconv(.c) *Complex {
        return box(a.val.re - b.val.re, a.val.im - b.val.im);
    }

    pub fn eq(a: *Complex, b: *Complex) callconv(.c) bool {
        return a.val.re == b.val.re and a.val.im == b.val.im;
    }

    pub fn ne(a: *Complex, b: *Complex) callconv(.c) bool {
        return !eq(a, b);
    }

    // The bytes of the parts, with -0.0 as 0.0 since the two are equal, as
    // B_complex_hash_parts in complx.h gives them to the hash of a value
    pub fn hash(a: *Complex, h: *common.Hasher) callconv(.c) ?*NoneType {
        const parts = [2]f64{
            if (a.val.re == 0.0) 0.0 else a.val.re,
            if (a.val.im == 0.0) 0.0 else a.val.im,
        };
        h.wyhash.update(std.mem.asBytes(&parts));
        return null;
    }

    pub fn str(z: *Complex) callconv(.c) *Str {
        return text(z);
    }

    pub fn repr(z: *Complex) callconv(.c) *Str {
        return text(z);
    }

    pub fn @"bool"(z: *Complex) callconv(.c) bool {
        return isTrue(z);
    }
};

// re + im * _Complex_I in C, whose real part is re + im * 0.0
fn fromParts(re: f64, im: f64) *Complex {
    return box(re + im * 0.0, im);
}

// B_complexG_new: the complex value of c, with witness wit
fn new(wit: *common.Number, x: Word) callconv(.c) *Complex {
    const z: *Complex = @ptrCast(@alignCast(wit.complex(x)));
    return box(z.val.re, z.val.im);
}

// B_complexD_: the methods of the class
const Methods = struct {
    // Returns None, which is NULL
    pub fn __init__(self: *Complex, wit: *common.Number, x: Word) callconv(.c) ?*NoneType {
        const z: *Complex = @ptrCast(@alignCast(wit.complex(x)));
        self.val = z.val;
        return null;
    }

    pub fn from_real_imag(wit1: *common.Real, wit2: *common.Real, re: Word, im: Word) callconv(.c) *Complex {
        return fromParts(wit1.float(re), wit2.float(im));
    }

    // One row of two words, which hold the bits of the parts
    pub fn __serialize__(self: *Complex, state: *State) callconv(.c) void {
        const row = c.@"$add_header"(serial_id, 2, state);
        row.blob()[0] = @ptrFromInt(@as(usize, @bitCast(self.val.re)));
        row.blob()[1] = @ptrFromInt(@as(usize, @bitCast(self.val.im)));
    }

    pub fn __deserialize__(_: ?*Complex, state: *State) callconv(.c) *Complex {
        const row = state.takeRow();
        const re: f64 = @bitCast(@intFromPtr(row.blob()[0]));
        const im: f64 = @bitCast(@intFromPtr(row.blob()[1]));
        return fromParts(re, im);
    }
};

// B_ShowD_complex
const Show = struct {
    const W = common.Opaque("struct B_ShowD_complex");

    pub fn __str__(_: ?*W, z: *Complex) callconv(.c) *Str {
        return text(z);
    }

    pub fn __repr__(_: ?*W, z: *Complex) callconv(.c) *Str {
        return text(z);
    }
};

// B_BoolD_complex
const BoolWitness = struct {
    const W = common.Opaque("struct B_BoolD_complex");

    pub fn __bool__(_: ?*W, z: *Complex) callconv(.c) bool {
        return isTrue(z);
    }
};

// B_NumberD_complex
const Number = struct {
    const W = common.Opaque("struct B_NumberD_complex");
    const F = Functions;

    pub fn __add__(_: ?*W, a: *Complex, b: *Complex) callconv(.c) *Complex {
        return F.add(a, b);
    }

    pub fn __zero__(_: ?*W) callconv(.c) *Complex {
        return F.zero();
    }

    pub fn __complex__(_: ?*W, z: *Complex) callconv(.c) *Complex {
        return z;
    }

    pub fn __mul__(_: ?*W, a: *Complex, b: *Complex) callconv(.c) *Complex {
        return F.mul(a, b);
    }

    pub fn __fromatom__(_: ?*W, a: ?*Atom) callconv(.c) *Complex {
        return F.fromatom(a);
    }

    pub fn __pow__(_: ?*W, a: *Complex, b: *Complex) callconv(.c) *Complex {
        return F.pow(a, b);
    }

    pub fn __neg__(_: ?*W, z: *Complex) callconv(.c) *Complex {
        return F.neg(z);
    }

    pub fn __pos__(_: ?*W, z: *Complex) callconv(.c) *Complex {
        return z;
    }

    pub fn real(_: ?*W, z: *Complex, wit: *common.Real) callconv(.c) Word {
        return F.real(z, wit);
    }

    pub fn imag(_: ?*W, z: *Complex, wit: *common.Real) callconv(.c) Word {
        return F.imag(z, wit);
    }

    pub fn __abs__(_: ?*W, z: *Complex, wit: *common.Real) callconv(.c) Word {
        return F.abs(z, wit);
    }

    pub fn conjugate(_: ?*W, z: *Complex) callconv(.c) *Complex {
        return F.conjugate(z);
    }
};

// B_DivD_complex
const Div = struct {
    const W = common.Opaque("struct B_DivD_complex");

    pub fn __truediv__(_: ?*W, a: *Complex, b: *Complex) callconv(.c) *Complex {
        return Functions.truediv(a, b);
    }
};

// B_MinusD_NumberD_complex
const Minus = struct {
    const W = common.Opaque("struct B_MinusD_NumberD_complex");

    pub fn __sub__(_: ?*W, a: *Complex, b: *Complex) callconv(.c) *Complex {
        return Functions.sub(a, b);
    }
};

// B_EqD_complex. Eq gives ne from it.
const Eq = struct {
    const W = common.Opaque("struct B_EqD_complex");

    pub fn __eq__(_: ?*W, a: *Complex, b: *Complex) callconv(.c) bool {
        return Functions.eq(a, b);
    }
};

// B_HashableD_complex
const Hashable = struct {
    const W = common.Opaque("struct B_HashableD_complex");

    pub fn hash(_: ?*W, a: *Complex, h: *common.Hasher) callconv(.c) ?*NoneType {
        return Functions.hash(a, h);
    }
};

// What this file exports
pub const c_exports = .{
    .{ "B_NumberD_complexD_", Number },
    .{ "B_DivD_complexD_", Div },
    .{ "B_MinusD_NumberD_complexD_", Minus },
    .{ "B_EqD_complexD_", Eq },
    .{ "B_HashableD_complexD_", Hashable },
    .{ "B_complexD_", Methods },
    .{ "B_ShowD_complexD_", Show },
    .{ "B_BoolD_complexD_", BoolWitness },
    .{ "B_complex_", Functions },
    .{ "B_complexG_new", &new },
};

comptime {
    common.exportAll(c_exports);
}
