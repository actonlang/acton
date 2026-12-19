void c_subclassQ_mainQ___ext_init__(void) {}

struct c_subclassQ_mainQ_Wide {
    struct c_subclassQ_mainQ_WideG_class *$class;
    int64_t w;
};
#define c_subclassQ_mainQ_WideG_GCFIELDS(F, X) \
    F(struct c_subclassQ_mainQ_Wide, w, X)

B_NoneType c_subclassQ_mainQ_WideD___init__(c_subclassQ_mainQ_Wide self, int64_t w) {
    self->w = w;
    return B_None;
}
