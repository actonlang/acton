void c_subclassQ_baseQ___ext_init__(void) {}

struct c_subclassQ_baseQ_Base {
    struct c_subclassQ_baseQ_BaseG_class *$class;
    int64_t x;
    B_int o;
};
#define c_subclassQ_baseQ_BaseG_GCFIELDS(F, X) \
    F(struct c_subclassQ_baseQ_Base, x, X) \
    F(struct c_subclassQ_baseQ_Base, o, X)

B_NoneType c_subclassQ_baseQ_BaseD___init__(c_subclassQ_baseQ_Base self, int64_t x) {
    self->x = x;
    self->o = NULL;
    return B_None;
}

int64_t c_subclassQ_baseQ_BaseD_get(c_subclassQ_baseQ_Base self) {
    return self->x;
}

struct c_subclassQ_baseQ_Plain {
    struct c_subclassQ_baseQ_PlainG_class *$class;
    int64_t x;
};
#define c_subclassQ_baseQ_PlainG_GCFIELDS(F, X) \
    F(struct c_subclassQ_baseQ_Plain, x, X)

B_NoneType c_subclassQ_baseQ_PlainD___init__(c_subclassQ_baseQ_Plain self, int64_t x) {
    self->x = x;
    return B_None;
}

int64_t c_subclassQ_baseQ_PlainD_get(c_subclassQ_baseQ_Plain self) {
    return self->x;
}

struct c_subclassQ_baseQ_Twin {
    struct c_subclassQ_baseQ_TwinG_class *$class;
    int64_t x;
};
#define c_subclassQ_baseQ_TwinG_GCFIELDS(F, X) \
    F(struct c_subclassQ_baseQ_Twin, x, X)

B_NoneType c_subclassQ_baseQ_TwinD___init__(c_subclassQ_baseQ_Twin self, int64_t x) {
    self->x = x;
    return B_None;
}

int64_t c_subclassQ_baseQ_TwinD_get(c_subclassQ_baseQ_Twin self) {
    return self->x;
}

struct c_subclassQ_baseQ_Thick {
    struct c_subclassQ_baseQ_ThickG_class *$class;
    int64_t t;
};
#define c_subclassQ_baseQ_ThickG_GCFIELDS(F, X) \
    F(struct c_subclassQ_baseQ_Thick, t, X)

B_NoneType c_subclassQ_baseQ_ThickD___init__(c_subclassQ_baseQ_Thick self, int64_t t) {
    self->t = t;
    return B_None;
}
