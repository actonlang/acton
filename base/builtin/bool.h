// The type bool. bool.zig has its methods, constructor, str and
// serialization, and the only two boxes, B_True and B_False. What C needs
// inline is here: the box struct and the box functions.

struct B_bool {
  struct B_boolG_class *$class;
  bool val;
};
#define B_boolG_GCFIELDS(F, X) F(struct B_bool, val, X)
ACTON_GC_CHECK_FIELDS(struct B_bool, B_boolG_GCFIELDS, 1);

extern B_bool B_True, B_False;

static inline B_bool toB_bool(bool b) {
    return b ? B_True : B_False;
}

static inline bool fromB_bool(B_bool b) {
    return b->val;
}

static inline bool B_bool_bool(B_bool b) {
    return b->val;
}

void B_boolD___serialize__(B_bool self, $Serial$state state);
B_bool B_boolD___deserialize__(B_bool self, $Serial$state state);

// The truth of a value of a class without __bool__
bool $default__bool__(B_value self);

B_str B_bool_str(B_bool self);
B_str B_bool_repr(B_bool self);
