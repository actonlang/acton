
struct B_float {
    struct B_floatG_class *$class;
    double val;
};
#define B_floatG_GCFIELDS(F, X) F(struct B_float, val, X)
ACTON_GC_CHECK_FIELDS(struct B_float, B_floatG_GCFIELDS, 1);

// #define B_RealD_floatG_new(...) B_RealFloatG_new(__VA_ARGS__)
// #define B_RealD_float B_RealFloat

B_float to$float(double x); // Dare not remove this; possibly used in compiler...?

B_float toB_float(double x);
double fromB_float(B_float x);

double B_floatG_new(B_atom a);

#define float_DIV(x,y)           (x/y)
#define float_pow(x,y)           (pow(x,y))

// Witness-free formatting and truth workers.
bool B_float_bool(B_float self);
B_str B_float_str(B_float self);
B_str B_float_repr(B_float self);
