// The type float. float.zig has its methods, constructor, str and
// serialization. What C needs inline is here: the box struct, the box
// functions, and float_DIV and float_pow for / and **.
//
// A box is allocated pointer-free: the only pointer in it is $class, which
// points to a static method table. Atomic memory is not zeroed, so toB_float
// writes every field and nothing may read the padding. box in float.zig makes
// boxes the same way: keep the two in step.

struct B_float {
    struct B_floatG_class *$class;
    double val;
};
#define B_floatG_GCFIELDS(F, X) F(struct B_float, val, X)
ACTON_GC_CHECK_FIELDS(struct B_float, B_floatG_GCFIELDS, 1);

static inline B_float toB_float(double x) {
    B_float res = acton_new(sizeof(struct B_float), &B_floatG_methods, GC_I_PTRFREE);
    res->val = x;
    return res;
}

// Generated C boxes floats with to$float
static inline B_float to$float(double x) {
    return toB_float(x);
}

static inline double fromB_float(B_float x) {
    return x->val;
}

static inline bool B_float_bool(B_float x) {
    return x->val != 0.0;
}

// / of floats in generated C
static inline double float_DIV(double x, double y) {
    return x / y;
}

// ** of floats in generated C
static inline double float_pow(double x, double y) {
    return pow(x, y);
}

double B_floatG_new(B_atom a);
void B_floatD___serialize__(B_float self, $Serial$state state);
B_float B_floatD___deserialize__(B_float self, $Serial$state state);
B_str B_float_str(B_float self);
B_str B_float_repr(B_float self);
