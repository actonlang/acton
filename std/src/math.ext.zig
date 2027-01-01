// The NotImplemented bodies of math.act: instructions where the CPU has them,
// and else functions of the C library

const std = @import("std");

// What this file uses of C
pub const c = struct {
    pub extern fn exp(x: f64) f64;
    pub extern fn log(x: f64) f64;
    pub extern fn sin(x: f64) f64;
    pub extern fn cos(x: f64) f64;
    pub extern fn tan(x: f64) f64;
    pub extern fn asin(x: f64) f64;
    pub extern fn acos(x: f64) f64;
    pub extern fn atan(x: f64) f64;
    pub extern fn sinh(x: f64) f64;
    pub extern fn cosh(x: f64) f64;
    pub extern fn tanh(x: f64) f64;
    pub extern fn asinh(x: f64) f64;
    pub extern fn acosh(x: f64) f64;
    pub extern fn atanh(x: f64) f64;
    pub extern fn ldexp(x: f64, exponent: c_int) f64;
};

pub fn sqrt(x: f64) callconv(.c) f64 {
    return @sqrt(x);
}

pub fn exp(x: f64) callconv(.c) f64 {
    return c.exp(x);
}

pub fn log(x: f64) callconv(.c) f64 {
    return c.log(x);
}

pub fn sin(x: f64) callconv(.c) f64 {
    return c.sin(x);
}

pub fn cos(x: f64) callconv(.c) f64 {
    return c.cos(x);
}

pub fn tan(x: f64) callconv(.c) f64 {
    return c.tan(x);
}

pub fn asin(x: f64) callconv(.c) f64 {
    return c.asin(x);
}

pub fn acos(x: f64) callconv(.c) f64 {
    return c.acos(x);
}

pub fn atan(x: f64) callconv(.c) f64 {
    return c.atan(x);
}

pub fn sinh(x: f64) callconv(.c) f64 {
    return c.sinh(x);
}

pub fn cosh(x: f64) callconv(.c) f64 {
    return c.cosh(x);
}

pub fn tanh(x: f64) callconv(.c) f64 {
    return c.tanh(x);
}

pub fn asinh(x: f64) callconv(.c) f64 {
    return c.asinh(x);
}

pub fn acosh(x: f64) callconv(.c) f64 {
    return c.acosh(x);
}

pub fn atanh(x: f64) callconv(.c) f64 {
    return c.atanh(x);
}

pub fn fma(x: f64, y: f64, z: f64) callconv(.c) f64 {
    return @mulAdd(f64, x, y, z);
}

// An exponent outside the range of c_int is far beyond that of a finite
// result other than 0, so the nearest c_int gives the same result
pub fn ldexp(x: f64, exponent: i64) callconv(.c) f64 {
    return c.ldexp(x, std.math.lossyCast(c_int, exponent));
}

pub const c_exports = .{
    .{ "stdQ_mathQ_sqrt", &sqrt },
    .{ "stdQ_mathQ_fma", &fma },
    .{ "stdQ_mathQ_exp", &exp },
    .{ "stdQ_mathQ_log", &log },
    .{ "stdQ_mathQ_sin", &sin },
    .{ "stdQ_mathQ_cos", &cos },
    .{ "stdQ_mathQ_tan", &tan },
    .{ "stdQ_mathQ_asin", &asin },
    .{ "stdQ_mathQ_acos", &acos },
    .{ "stdQ_mathQ_atan", &atan },
    .{ "stdQ_mathQ_sinh", &sinh },
    .{ "stdQ_mathQ_cosh", &cosh },
    .{ "stdQ_mathQ_tanh", &tanh },
    .{ "stdQ_mathQ_asinh", &asinh },
    .{ "stdQ_mathQ_acosh", &acosh },
    .{ "stdQ_mathQ_atanh", &atanh },
    .{ "stdQ_mathQ_ldexp", &ldexp },
};
