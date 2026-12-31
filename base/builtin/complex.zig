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
const str_format = @import("str_format.zig");
const Float = @import("float.zig").Float;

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

    // The parts as a hash takes them, with -0.0 as 0.0 since the two are
    // equal. B_hash in hasher.zig hashes the same.
    pub fn hashParts(z: Value) [2]f64 {
        return .{ if (z.re == 0.0) 0.0 else z.re, if (z.im == 0.0) 0.0 else z.im };
    }
};

// struct B_complex in complx.h
pub const Complex = extern struct {
    class: *Class,
    val: Value,

    pub const c_name = "struct B_complex";

    // toB_complex in complx.h makes boxes the same way, with acton_new and
    // GC_I_PTRFREE. Keep the two in step. toB_complex is static inline, which
    // Zig cannot call.
    pub inline fn box(re: f64, im: f64) *Complex {
        return common.new(Complex{ .class = &c.B_complexG_methods, .val = .{ .re = re, .im = im } });
    }

    inline fn of(v: Value) *Complex {
        return box(v.re, v.im);
    }

    // re + im * _Complex_I in C, whose real part is re + im * 0.0
    fn fromParts(re: f64, im: f64) *Complex {
        return box(re + im * 0.0, im);
    }

    // The complex value of x, with witness wit
    fn new(wit: *common.Number, x: Word) callconv(.c) *Complex {
        const z: *Complex = @ptrCast(@alignCast(wit.complex(x)));
        return box(z.val.re, z.val.im);
    }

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

    // What generated code calls for a complex without a witness

    fn add(a: *Complex, b: *Complex) callconv(.c) *Complex {
        return box(a.val.re + b.val.re, a.val.im + b.val.im);
    }

    fn zero() callconv(.c) *Complex {
        return box(0.0, 0.0);
    }

    fn complex(z: *Complex) callconv(.c) *Complex {
        return z;
    }

    fn mul(a: *Complex, b: *Complex) callconv(.c) *Complex {
        return of(c.__muldc3(a.val.re, a.val.im, b.val.re, b.val.im));
    }

    fn fromatom(_: ?*Atom) callconv(.c) *Complex {
        common.raise(&c.B_NotImplementedErrorG_methods, "__fromatom__ not implemented for complex");
    }

    fn pow(a: *Complex, b: *Complex) callconv(.c) *Complex {
        return of(c.cpow(a.val, b.val));
    }

    fn neg(z: *Complex) callconv(.c) *Complex {
        return box(-z.val.re, -z.val.im);
    }

    fn pos(z: *Complex) callconv(.c) *Complex {
        return z;
    }

    fn real(z: *Complex, wit: *common.Real) callconv(.c) Word {
        return wit.fromatom(Float.box(z.val.re));
    }

    fn imag(z: *Complex, wit: *common.Real) callconv(.c) Word {
        return wit.fromatom(Float.box(z.val.im));
    }

    fn abs(z: *Complex, wit: *common.Real) callconv(.c) Word {
        return wit.fromatom(Float.box(c.cabs(z.val)));
    }

    fn conjugate(z: *Complex) callconv(.c) *Complex {
        return box(z.val.re, -z.val.im);
    }

    fn truediv(a: *Complex, b: *Complex) callconv(.c) *Complex {
        if (b.val.re == 0.0 and b.val.im == 0.0)
            common.raise(&c.B_ZeroDivisionErrorG_methods, "complex truediv: divisor is zero");
        return of(c.__divdc3(a.val.re, a.val.im, b.val.re, b.val.im));
    }

    fn sub(a: *Complex, b: *Complex) callconv(.c) *Complex {
        return box(a.val.re - b.val.re, a.val.im - b.val.im);
    }

    fn eq(a: *Complex, b: *Complex) callconv(.c) bool {
        return a.val.re == b.val.re and a.val.im == b.val.im;
    }

    fn ne(a: *Complex, b: *Complex) callconv(.c) bool {
        return !eq(a, b);
    }

    fn hash(a: *Complex, h: *common.Hasher) callconv(.c) ?*NoneType {
        h.wyhash.update(std.mem.asBytes(&a.val.hashParts()));
        return null;
    }

    // str and repr, which are the same
    fn text(z: *Complex) callconv(.c) *Str {
        return str_format.format("%f + %f*I", &.{ .of(z.val.re), .of(z.val.im) });
    }

    fn @"bool"(z: *Complex) callconv(.c) bool {
        return z.val.re != 0.0 or z.val.im != 0.0;
    }
};

const ShowD_complex = opaque {
    pub const c_name = "struct B_ShowD_complex";

    pub fn __str__(_: ?*ShowD_complex, z: *Complex) callconv(.c) *Str {
        return z.text();
    }

    pub fn __repr__(_: ?*ShowD_complex, z: *Complex) callconv(.c) *Str {
        return z.text();
    }
};

const BoolD_complex = opaque {
    pub const c_name = "struct B_BoolD_complex";

    pub fn __bool__(_: ?*BoolD_complex, z: *Complex) callconv(.c) bool {
        return z.bool();
    }
};

const NumberD_complex = opaque {
    pub const c_name = "struct B_NumberD_complex";

    pub fn __add__(_: ?*NumberD_complex, a: *Complex, b: *Complex) callconv(.c) *Complex {
        return a.add(b);
    }

    pub fn __zero__(_: ?*NumberD_complex) callconv(.c) *Complex {
        return Complex.zero();
    }

    pub fn __complex__(_: ?*NumberD_complex, z: *Complex) callconv(.c) *Complex {
        return z;
    }

    pub fn __mul__(_: ?*NumberD_complex, a: *Complex, b: *Complex) callconv(.c) *Complex {
        return a.mul(b);
    }

    pub fn __fromatom__(_: ?*NumberD_complex, a: ?*Atom) callconv(.c) *Complex {
        return Complex.fromatom(a);
    }

    pub fn __pow__(_: ?*NumberD_complex, a: *Complex, b: *Complex) callconv(.c) *Complex {
        return a.pow(b);
    }

    pub fn __neg__(_: ?*NumberD_complex, z: *Complex) callconv(.c) *Complex {
        return z.neg();
    }

    pub fn __pos__(_: ?*NumberD_complex, z: *Complex) callconv(.c) *Complex {
        return z;
    }

    pub fn real(_: ?*NumberD_complex, z: *Complex, wit: *common.Real) callconv(.c) Word {
        return z.real(wit);
    }

    pub fn imag(_: ?*NumberD_complex, z: *Complex, wit: *common.Real) callconv(.c) Word {
        return z.imag(wit);
    }

    pub fn __abs__(_: ?*NumberD_complex, z: *Complex, wit: *common.Real) callconv(.c) Word {
        return z.abs(wit);
    }

    pub fn conjugate(_: ?*NumberD_complex, z: *Complex) callconv(.c) *Complex {
        return z.conjugate();
    }
};

const DivD_complex = opaque {
    pub const c_name = "struct B_DivD_complex";

    pub fn __truediv__(_: ?*DivD_complex, a: *Complex, b: *Complex) callconv(.c) *Complex {
        return a.truediv(b);
    }
};

const MinusD_NumberD_complex = opaque {
    pub const c_name = "struct B_MinusD_NumberD_complex";

    pub fn __sub__(_: ?*MinusD_NumberD_complex, a: *Complex, b: *Complex) callconv(.c) *Complex {
        return a.sub(b);
    }
};

// Eq gives ne from it
const EqD_complex = opaque {
    pub const c_name = "struct B_EqD_complex";

    pub fn __eq__(_: ?*EqD_complex, a: *Complex, b: *Complex) callconv(.c) bool {
        return a.eq(b);
    }
};

const HashableD_complex = opaque {
    pub const c_name = "struct B_HashableD_complex";

    pub fn hash(_: ?*HashableD_complex, a: *Complex, h: *common.Hasher) callconv(.c) ?*NoneType {
        return a.hash(h);
    }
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

// What this file exports
pub const c_exports = .{
    .{ "B_complexG_new", &Complex.new },
    .{ "B_complexD_", Complex },
    .{ "B_complex_add", &Complex.add },
    .{ "B_complex_zero", &Complex.zero },
    .{ "B_complex_complex", &Complex.complex },
    .{ "B_complex_mul", &Complex.mul },
    .{ "B_complex_fromatom", &Complex.fromatom },
    .{ "B_complex_pow", &Complex.pow },
    .{ "B_complex_neg", &Complex.neg },
    .{ "B_complex_pos", &Complex.pos },
    .{ "B_complex_real", &Complex.real },
    .{ "B_complex_imag", &Complex.imag },
    .{ "B_complex_abs", &Complex.abs },
    .{ "B_complex_conjugate", &Complex.conjugate },
    .{ "B_complex_truediv", &Complex.truediv },
    .{ "B_complex_sub", &Complex.sub },
    .{ "B_complex_eq", &Complex.eq },
    .{ "B_complex_ne", &Complex.ne },
    .{ "B_complex_hash", &Complex.hash },
    .{ "B_complex_str", &Complex.text },
    .{ "B_complex_repr", &Complex.text },
    .{ "B_complex_bool", &Complex.bool },
    .{ "B_ShowD_complexD_", ShowD_complex },
    .{ "B_BoolD_complexD_", BoolD_complex },
    .{ "B_NumberD_complexD_", NumberD_complex },
    .{ "B_DivD_complexD_", DivD_complex },
    .{ "B_MinusD_NumberD_complexD_", MinusD_NumberD_complex },
    .{ "B_EqD_complexD_", EqD_complex },
    .{ "B_HashableD_complexD_", HashableD_complex },
};

comptime {
    common.exportAll(@This());
}
