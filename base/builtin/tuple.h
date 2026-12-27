struct B_tupleG_class {
    char *$name;
    GC_word $GCdescr;
    int $class_id;
    $SuperG_class $superclass;
    B_NoneType (*__init__)(B_tuple,int,...);
    void (*__serialize__)(B_tuple,$Serial$state); 
    B_tuple (*__deserialize__)(B_tuple,$Serial$state);
};

struct B_tuple {
    struct B_tupleG_class *$class;
    int size;
    $WORD components[];
};
// The components of a tuple follow its struct, as many as its size, so
// they are not in its field list: a tuple is an object of the normal
// kind, which the collector scans whole.
#define B_tupleG_GCFIELDS(F, X) F(struct B_tuple, size, X)
ACTON_GC_CHECK_FIELDS(struct B_tuple, B_tupleG_GCFIELDS, 1);

// The builtin tuple. tuple.zig has its class, serialization, str and truth,
// utils.c its __init__, which is variadic.
extern struct B_tupleG_class B_tupleG_methods;
B_NoneType B_tupleD___init__(B_tuple, int, ...);
B_tuple B_tupleG_new(int,...);

// tuple3 in str.zig makes tuples of three as $NEWTUPLE does: keep the two in
// step
#define $NEWTUPLE(B_len, ...)  ({ B_tuple $t = acton_new(sizeof(struct B_tuple)+B_len*sizeof($WORD), &B_tupleG_methods, GC_I_NORMAL); \
            $t->$class->__init__($t, B_len, __VA_ARGS__);                \
            $t; })

#define $NEWTUPLE0  ({ B_tuple $t = acton_new(sizeof(struct B_tuple), &B_tupleG_methods, GC_I_NORMAL); \
            $t->$class->__init__($t,0);                                  \
            $t; })

// Component formatting uses the Show evidence carried by the tuple witness.
B_str B_tuple_str(B_tuple self, B_tuple witnesses);
bool B_tuple_bool(B_tuple self);
