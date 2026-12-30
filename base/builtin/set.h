// set.zig and slot_table.zig have the set. This is what C sees of it.
struct B_set {
    struct B_setG_class *$class;
    B_Hashable hashwit;             // element hashing/equality policy, set at construction
    void *table;                    // the hashtable, NULL in an empty set that has none yet
    int64_t numelements;
    int64_t fill;                   // numelements and the deleted entries in table
    uint64_t mask;                  // the number of slots of table less one
};
#define B_setG_GCFIELDS(F, X)       \
    F(struct B_set, hashwit, X)     \
    F(struct B_set, table, X)       \
    F(struct B_set, numelements, X) \
    F(struct B_set, fill, X)        \
    F(struct B_set, mask, X)
ACTON_GC_CHECK_FIELDS(struct B_set, B_setG_GCFIELDS, 1);

void B_setD___serialize__(B_set self, $Serial$state state);
B_set B_setD___deserialize__(B_set self, $Serial$state state);

// Sets the descriptors of the classes of the tables
void B_set_register_tables(void);

// Operations that generated code and the protocol wrappers call
static inline int64_t $setD_U__len(B_set self) {
    return self->numelements;
}
// An empty set with a table that has room for n elements
B_set B_set_sized(B_Hashable hashwit, size_t n);
bool B_set_bool(B_set self);
bool B_set_contains(B_set s, $WORD elem);
bool B_set_eq(B_set a, B_set b);
bool B_set_gt(B_set a, B_set b);
bool B_set_ge(B_set a, B_set b);
bool B_set_isdisjoint(B_set a, B_set b);
B_NoneType B_set_add(B_set s, $WORD elem);
B_NoneType B_set_discard(B_set s, $WORD elem);
$WORD B_set_pop(B_set s);
B_NoneType B_set_update(B_set s, B_Iterable wit, $WORD other);
B_Iterator B_set_iter(B_set s);
// New sets
B_set B_set_or(B_set a, B_set b);
B_set B_set_and(B_set a, B_set b);
B_set B_set_sub(B_set a, B_set b);
B_set B_set_xor(B_set a, B_set b);
// These change a and return it
B_set B_set_ior(B_set a, B_set b);
B_set B_set_iand(B_set a, B_set b);
B_set B_set_isub(B_set a, B_set b);
B_set B_set_ixor(B_set a, B_set b);
// Formatting uses the element Show witnesses, independently of stored hashing.
B_str B_set_str(B_set self, B_Show elements);

// Iterators over sets /////////////////////////////////////////////////////////

typedef struct B_IteratorD_set *B_IteratorD_set;

struct B_IteratorD_setG_class {
    char *$name;
    GC_word $GCdescr;
    int $class_id;
    $SuperG_class $superclass;
    void (*__init__)(B_IteratorD_set, B_set);
    void (*__serialize__)(B_IteratorD_set, $Serial$state);
    B_IteratorD_set (*__deserialize__)(B_IteratorD_set, $Serial$state);
    bool (*__next__)(B_IteratorD_set, $WORD *);
};

struct B_IteratorD_set {
    struct B_IteratorD_setG_class *$class;
    B_set src;
    uint64_t nxt;
};
#define B_IteratorD_setG_GCFIELDS(F, X) \
    F(struct B_IteratorD_set, src, X)   \
    F(struct B_IteratorD_set, nxt, X)
ACTON_GC_CHECK_FIELDS(struct B_IteratorD_set, B_IteratorD_setG_GCFIELDS, 1);

extern struct B_IteratorD_setG_class B_IteratorD_setG_methods;
// Generated code calls this for a loop. It sets $class last, so that the
// compiler knows what __next__ is.
static inline B_Iterator B_set_iter_init(B_IteratorD_set iter, B_set src) {
    iter->src = src;
    iter->nxt = 1;
    iter->$class = &B_IteratorD_setG_methods;
    return (B_Iterator)iter;
}

// set.zig and slot_table.zig mirror these C layouts and constants
_Static_assert(SET_ID == 9, "set.zig: class id");
_Static_assert(offsetof(struct B_set, hashwit) == 8, "slot_table.zig: Slots");
_Static_assert(offsetof(struct B_set, table) == 16, "slot_table.zig: Slots");
_Static_assert(offsetof(struct B_set, numelements) == 24, "slot_table.zig: Slots");
_Static_assert(offsetof(struct B_set, fill) == 32, "slot_table.zig: Slots");
_Static_assert(offsetof(struct B_set, mask) == 40, "slot_table.zig: Slots");
_Static_assert(offsetof(struct B_IteratorD_set, src) == 8, "set.zig: IteratorD_set");
_Static_assert(offsetof(struct B_IteratorD_set, nxt) == 16, "set.zig: IteratorD_set");
_Static_assert(offsetof(struct B_SetD_set, W_HashableD_AD_SetD_set) == 56, "set.zig: SetD_set");
_Static_assert(offsetof(struct B_ShowD_set, W_ShowD_AD_ShowD_set) == 16, "set.zig: ShowD_set");
