// The type of None. none.zig has its class, str and serialization.
struct B_NoneTypeG_class {
    char *$name;
    GC_word $GCdescr;
    int $class_id;
    $SuperG_class $superclass;
    void (*__init__)(B_NoneType);
    void (*__serialize__)(B_NoneType,$Serial$state);
    B_NoneType (*__deserialize__)(B_NoneType,$Serial$state);
};

struct B_NoneType {
    struct B_NoneTypeG_class *$class;
};
#define B_NoneTypeG_GCFIELDS(F, X)
ACTON_GC_CHECK_FIELDS(struct B_NoneType, B_NoneTypeG_GCFIELDS, 1);

extern struct B_NoneTypeG_class B_NoneTypeG_methods;
B_NoneType B_NoneTypeG_new();

// Shared immutable string representation of None.
extern B_str const B_None_str;
