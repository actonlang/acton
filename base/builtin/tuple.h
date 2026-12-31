struct B_tupleG_class {
    char *$name;
    GC_word $GCdescr;
    int $class_id;
    $SuperG_class $superclass;
    B_NoneType (*__init__)(B_tuple); // null: B_tuple_of makes a tuple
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

// The builtin tuple, which tuple.zig defines
extern struct B_tupleG_class B_tupleG_methods;

// A new tuple of size components
B_tuple B_tuple_of(int64_t size, const $WORD *components);
#define $NEWTUPLE(size, ...) B_tuple_of(size, ($WORD[]){ __VA_ARGS__ })
#define $NEWTUPLE0 B_tuple_of(0, NULL)

// Component formatting uses the Show evidence carried by the tuple witness.
B_str B_tuple_str(B_tuple self, B_tuple witnesses);
bool B_tuple_bool(B_tuple self);
