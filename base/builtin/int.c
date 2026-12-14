/*
 * Copyright (C) 2019-2021 Data Ductus AB
 *
 * Redistribution and use in source and binary forms, with or without modification, are permitted provided that the following conditions are met:
 *
 * 1. Redistributions of source code must retain the above copyright notice, this list of conditions and the following disclaimer.
 *
 * 2. Redistributions in binary form must reproduce the above copyright notice, this list of conditions and the following disclaimer in the documentation and/or other materials provided with the distribution.
 *
 * 3. Neither the name of the copyright holder nor the names of its contributors may be used to endorse or promote products derived from this software without specific prior written permission.
 *
 * THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDERS AND CONTRIBUTORS "AS IS" AND ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT LIMITED TO, THE IMPLIED WARRANTIES OF MERCHANTABILITY AND FITNESS FOR A PARTICULAR PURPOSE ARE DISCLAIMED. IN NO EVENT SHALL THE COPYRIGHT HOLDER OR CONTRIBUTORS BE LIABLE FOR ANY DIRECT, INDIRECT, INCIDENTAL, SPECIAL, EXEMPLARY, OR CONSEQUENTIAL DAMAGES (INCLUDING, BUT NOT LIMITED TO, PROCUREMENT OF SUBSTITUTE GOODS OR SERVICES; LOSS OF USE, DATA, OR PROFITS; OR BUSINESS INTERRUPTION) HOWEVER CAUSED AND ON ANY THEORY OF LIABILITY, WHETHER IN CONTRACT, STRICT LIABILITY, OR TORT (INCLUDING NEGLIGENCE OR OTHERWISE) ARISING IN ANY WAY OUT OF THE USE OF THIS SOFTWARE, EVEN IF ADVISED OF THE POSSIBILITY OF SUCH DAMAGE.
 */

// The fixed-width int types int, i32, i16, i8, u64, u32, u16, u8 and u1 are in
// int.zig and int.h. Here are their ZeroDivisionErrors and what int.zig cannot
// do itself.

#define B_FIXED_INT_ERRORS(T)                                                \
    struct B_ZeroDivisionError B_##T##_truediv_zero_error =                  \
        STATIC_EXCEPTION(B_ZeroDivisionError, #T " truediv: division by zero"); \
    struct B_ZeroDivisionError B_##T##_floordiv_zero_error =                 \
        STATIC_EXCEPTION(B_ZeroDivisionError, #T " floordiv: division by zero"); \
    struct B_ZeroDivisionError B_##T##_mod_zero_error =                      \
        STATIC_EXCEPTION(B_ZeroDivisionError, #T " mod: division by zero");

B_FIXED_INT_ERRORS(int)
B_FIXED_INT_ERRORS(i32)
B_FIXED_INT_ERRORS(i16)
B_FIXED_INT_ERRORS(i8)
B_FIXED_INT_ERRORS(u64)
B_FIXED_INT_ERRORS(u32)
B_FIXED_INT_ERRORS(u16)
B_FIXED_INT_ERRORS(u8)
B_FIXED_INT_ERRORS(u1)

// Zig has no complex double
B_complex int_complex(double x) {
    return toB_complex(x);
}

// The method tables of the witnesses are generated C
$WORD int_real_fromatom(B_Real wit, B_atom a) {
    return wit->$class->__fromatom__(wit, a);
}

$WORD int_integral_fromatom(B_Integral wit, B_atom a) {
    return wit->$class->__fromatom__(wit, a);
}

void int_raise_negative_exponent(const char *type, int64_t e) {
    char errmsg[64];
    snprintf(errmsg, sizeof(errmsg), "%s.__pow__: negative exponent %" PRId64, type, e);
    RAISE(B_ValueError, actStrFromCStringCopy(errmsg));
}

void int_raise_out_of_range(const char *type, B_bigint b) {
    char errmsg[1024];
    snprintf(errmsg, sizeof(errmsg), "%s(): value %s out of range for type %s", type, get_str(&b->val), type);
    RAISE(B_ValueError, actStrFromCStringCopy(errmsg));
}
