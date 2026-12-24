// iset.zig and hash_tree.zig have the immutable set. This is what C sees of
// it.
//
// An immutable set. It has one of two forms:
// - flat: table is the hash table of a set, or NULL if the iset is empty and
//   has none.
// - changed, made by the operators: mask is 0, and table is a Tree of
//   hash_tree.zig, which holds the hash table of a flat iset and the elements
//   that differ from it.
// Nothing reachable through table is written once the iset is built, so isets
// share tables, nodes and entries.
//
// freeze() turns a set into a flat iset in place, so the two structs have one
// layout.
struct B_iset {
    struct B_isetG_class *$class;
    B_Hashable hashwit;             // element hashing/equality policy, set at construction
    void *table;
    int64_t numelements;
    int64_t fill;
    uint64_t mask;
};
#define B_isetG_GCFIELDS(F, X)       \
    F(struct B_iset, hashwit, X)     \
    F(struct B_iset, table, X)       \
    F(struct B_iset, numelements, X) \
    F(struct B_iset, fill, X)        \
    F(struct B_iset, mask, X)
ACTON_GC_CHECK_FIELDS(struct B_iset, B_isetG_GCFIELDS, 1);

_Static_assert(sizeof(struct B_set) == sizeof(struct B_iset),
               "set and iset must have the same size");
_Static_assert(offsetof(struct B_set, hashwit) == offsetof(struct B_iset, hashwit),
               "set and iset must have the same Hashable offset");
_Static_assert(offsetof(struct B_set, table) == offsetof(struct B_iset, table),
               "set and iset must have the same table offset");
_Static_assert(offsetof(struct B_set, numelements) == offsetof(struct B_iset, numelements),
               "set and iset must have the same element-count offset");
_Static_assert(offsetof(struct B_set, fill) == offsetof(struct B_iset, fill),
               "set and iset must have the same fill offset");
_Static_assert(offsetof(struct B_set, mask) == offsetof(struct B_iset, mask),
               "set and iset must have the same mask offset");

void B_isetD___serialize__(B_iset self, $Serial$state state);
B_iset B_isetD___deserialize__(B_iset self, $Serial$state state);

// Operations that generated code and the protocol wrappers call
static inline int64_t $isetD_U__len(B_iset self) {
    return self->numelements;
}
bool B_iset_bool(B_iset self);
bool B_iset_contains(B_iset s, $WORD elem);
bool B_iset_eq(B_iset a, B_iset b);
bool B_iset_gt(B_iset a, B_iset b);
bool B_iset_ge(B_iset a, B_iset b);
bool B_iset_isdisjoint(B_iset a, B_iset b);
B_Iterator B_iset_iter(B_iset s);
B_iset B_iset_or(B_iset a, B_iset b);
B_iset B_iset_and(B_iset a, B_iset b);
B_iset B_iset_sub(B_iset a, B_iset b);
B_iset B_iset_xor(B_iset a, B_iset b);
B_NoneType B_iset_hash(B_iset s, B_hasher h);
// Formatting uses the element Show witnesses, independently of stored hashing.
B_str B_iset_str(B_iset self, B_Show elements);

// Iterators over isets ////////////////////////////////////////////////////////

typedef struct B_IteratorD_iset *B_IteratorD_iset;

struct B_IteratorD_isetG_class {
    char *$name;
    GC_word $GCdescr;
    int $class_id;
    $SuperG_class $superclass;
    void (*__init__)(B_IteratorD_iset, B_iset);
    void (*__serialize__)(B_IteratorD_iset, $Serial$state);
    B_IteratorD_iset (*__deserialize__)(B_IteratorD_iset, $Serial$state);
    bool (*__next__)(B_IteratorD_iset, $WORD *);
};

// As struct B_IteratorD_idict
struct B_IteratorD_iset {
    struct B_IteratorD_isetG_class *$class;
    B_iset src;
    int64_t nxt;
    int64_t end;
    int64_t run_end;
    uintptr_t base;
    uintptr_t leaf;
};
#define B_IteratorD_isetG_GCFIELDS(F, X)     \
    F(struct B_IteratorD_iset, src, X)       \
    F(struct B_IteratorD_iset, nxt, X)       \
    F(struct B_IteratorD_iset, end, X)       \
    F(struct B_IteratorD_iset, run_end, X)   \
    F(struct B_IteratorD_iset, base, X)      \
    F(struct B_IteratorD_iset, leaf, X)
ACTON_GC_CHECK_FIELDS(struct B_IteratorD_iset, B_IteratorD_isetG_GCFIELDS, 1);

extern struct B_IteratorD_isetG_class B_IteratorD_isetG_methods;
// Sets every field but $class. B_iset_iter_init, which generated code calls
// for a loop, sets that last, so that the compiler knows what __next__ is.
void B_iset_iter_start(B_IteratorD_iset iter, B_iset src);
static inline B_Iterator B_iset_iter_init(B_IteratorD_iset iter, B_iset src) {
    B_iset_iter_start(iter, src);
    iter->$class = &B_IteratorD_isetG_methods;
    return (B_Iterator)iter;
}

// iset.zig and hash_tree.zig mirror these C layouts and constants
_Static_assert(ISET_ID == 70, "iset.zig: class id");
_Static_assert(sizeof(struct B_IteratorD_iset) == sizeof(struct B_IteratorD_idict), "hash_tree.zig: Iter");
_Static_assert(offsetof(struct B_IteratorD_iset, src) == offsetof(struct B_IteratorD_idict, src), "hash_tree.zig: Iter");
_Static_assert(offsetof(struct B_IteratorD_iset, nxt) == offsetof(struct B_IteratorD_idict, nxt), "hash_tree.zig: Iter");
_Static_assert(offsetof(struct B_IteratorD_iset, end) == offsetof(struct B_IteratorD_idict, end), "hash_tree.zig: Iter");
_Static_assert(offsetof(struct B_IteratorD_iset, run_end) == offsetof(struct B_IteratorD_idict, run_end), "hash_tree.zig: Iter");
_Static_assert(offsetof(struct B_IteratorD_iset, base) == offsetof(struct B_IteratorD_idict, base), "hash_tree.zig: Iter");
_Static_assert(offsetof(struct B_IteratorD_iset, leaf) == offsetof(struct B_IteratorD_idict, leaf), "hash_tree.zig: Iter");
_Static_assert(offsetof(struct B_ISetD_iset, W_HashableD_AD_ISetD_iset) == 48, "iset.zig: SetWitness");
_Static_assert(offsetof(struct B_ShowD_iset, W_ShowD_AD_ShowD_iset) == 16, "set.zig: ShowWitness");
_Static_assert(offsetof(struct B_hasher, _hasher) == 8, "iset.zig: Hasher");
