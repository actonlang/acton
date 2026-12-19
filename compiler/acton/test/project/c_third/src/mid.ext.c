void c_thirdQ_midQ___ext_init__(void) {}

struct c_thirdQ_midQ_Near {
    struct c_thirdQ_midQ_NearG_class *$class;
    int64_t n;
};
#define c_thirdQ_midQ_NearG_GCFIELDS(F, X) \
    F(struct c_thirdQ_midQ_Near, n, X)

B_NoneType c_thirdQ_midQ_NearD___init__(c_thirdQ_midQ_Near self, int64_t n) {
    self->n = n;
    return B_None;
}
