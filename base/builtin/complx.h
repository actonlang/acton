/*
 * This file is deliberately named complx.h to avoid collisions under gcc or
 * clang. Details are murky, is it with the standard complex.h? (Path should be
 * different, no?) Björn should know the details..
 */
#include <complex.h>

// The type complex. complex.zig has its methods, constructors, str and
// serialization, and the functions below that generated C calls. What C
// needs inline is here: the box struct and the box function.
//
// A box is allocated pointer-free: the only pointer in it is $class, which
// points to a static method table. box in complex.zig makes boxes the same
// way: keep the two in step.

struct B_complex {
    struct B_complexG_class *$class;
    complex double val;
};
#define B_complexG_GCFIELDS(F, X) F(struct B_complex, val, X)
ACTON_GC_CHECK_FIELDS(struct B_complex, B_complexG_GCFIELDS, 1);

// The parts of value as hashed, with -0.0 as 0.0 since the two are equal
static inline void B_complex_hash_parts(complex double value, double parts[2]) {
    parts[0] = creal(value);
    parts[1] = cimag(value);
    if (parts[0] == 0.0)
        parts[0] = 0.0;
    if (parts[1] == 0.0)
        parts[1] = 0.0;
}

static inline B_complex toB_complex(complex double c) {
    B_complex res = acton_new(sizeof(struct B_complex), &B_complexG_methods, GC_I_PTRFREE);
    res->val = c;
    return res;
}

// What generated C calls for the methods; the conversions to Real still take
// their witness
B_complex B_complex_add(B_complex a, B_complex b);
B_complex B_complex_zero(void);
B_complex B_complex_complex(B_complex c);
B_complex B_complex_mul(B_complex a, B_complex b);
B_complex B_complex_fromatom(B_atom a);
B_complex B_complex_pow(B_complex a, B_complex b);
B_complex B_complex_neg(B_complex c);
B_complex B_complex_pos(B_complex c);
$WORD B_complex_real(B_complex c, B_Real wit2);
$WORD B_complex_imag(B_complex c, B_Real wit2);
$WORD B_complex_abs(B_complex c, B_Real wit2);
B_complex B_complex_conjugate(B_complex c);
B_complex B_complex_truediv(B_complex a, B_complex b);
B_complex B_complex_sub(B_complex a, B_complex b);
bool B_complex_eq(B_complex a, B_complex b);
bool B_complex_ne(B_complex a, B_complex b);
B_NoneType B_complex_hash(B_complex a, B_hasher h);

void B_complexD___serialize__(B_complex self, $Serial$state state);
B_complex B_complexD___deserialize__(B_complex self, $Serial$state state);
bool B_complex_bool(B_complex self);
B_str B_complex_str(B_complex self);
B_str B_complex_repr(B_complex self);
