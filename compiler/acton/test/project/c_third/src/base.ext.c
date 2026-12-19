void c_thirdQ_baseQ___ext_init__(void) {}

struct c_thirdQ_baseQ_Base {
    struct c_thirdQ_baseQ_BaseG_class *$class;
    int64_t x;
    B_int o;
    B_str s;
};
#define c_thirdQ_baseQ_BaseG_GCFIELDS(F, X) \
    F(struct c_thirdQ_baseQ_Base, x, X) \
    F(struct c_thirdQ_baseQ_Base, o, X) \
    F(struct c_thirdQ_baseQ_Base, s, X)

B_NoneType c_thirdQ_baseQ_BaseD___init__(c_thirdQ_baseQ_Base self, int64_t x) {
    self->x = x;
    self->o = NULL;
    ACTON_STORE(self, self->s, actStrFromCString("base"));
    return B_None;
}

struct c_thirdQ_baseQ_Cell {
    struct c_thirdQ_baseQ_CellG_class *$class;
    $WORD v;
    $WORD ov;
};
#define c_thirdQ_baseQ_CellG_GCFIELDS(F, X) \
    F(struct c_thirdQ_baseQ_Cell, v, X) \
    F(struct c_thirdQ_baseQ_Cell, ov, X)

B_NoneType c_thirdQ_baseQ_CellD___init__(c_thirdQ_baseQ_Cell self, $WORD v) {
    ACTON_STORE(self, self->v, v);
    self->ov = NULL;
    return B_None;
}
