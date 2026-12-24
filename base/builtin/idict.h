// idict.zig and hash_tree.zig have the immutable dict. This is what C sees of
// it.
//
// An immutable dict. It has one of two forms, which the object that table
// points to tells apart:
// - flat: table is the hash table of a dict, or NULL if the idict is empty.
// - changed, made by the operators: table is a struct B_idict_tree, which
//   holds the hash table of a flat idict and the entries that differ from it.
// A lookup reads the size of the table, which is 0 in a struct B_idict_tree,
// before anything else. Nothing reachable through table is written once the
// idict is built, so idicts share tables, nodes and entries.
//
// freeze() turns a dict into a flat idict in place, so the two structs have
// one layout.
struct B_idict {
    struct B_idictG_class *$class;
    B_Hashable hashwit;             // key hashing/equality policy, set at construction
    int64_t numelements;
    $table table;
};
#define B_idictG_GCFIELDS(F, X)       \
    F(struct B_idict, hashwit, X)     \
    F(struct B_idict, numelements, X) \
    F(struct B_idict, table, X)
ACTON_GC_CHECK_FIELDS(struct B_idict, B_idictG_GCFIELDS, 1);

_Static_assert(sizeof(struct B_dict) == sizeof(struct B_idict),
               "dict and idict must have the same size");
_Static_assert(offsetof(struct B_dict, hashwit) == offsetof(struct B_idict, hashwit),
               "dict and idict must have the same Hashable offset");
_Static_assert(offsetof(struct B_dict, numelements) == offsetof(struct B_idict, numelements),
               "dict and idict must have the same element-count offset");
_Static_assert(offsetof(struct B_dict, table) == offsetof(struct B_idict, table),
               "dict and idict must have the same table offset");

void B_idictD___serialize__(B_idict self, $Serial$state state);
B_idict B_idictD___deserialize__(B_idict self, $Serial$state state);

// Operations that generated code and the protocol wrappers call
static inline int64_t $idictD_U__len(B_idict self) {
    return self->numelements;
}
bool B_idict_bool(B_idict self);
bool B_idict_contains(B_idict d, $WORD key);
$WORD B_idict_getitem(B_idict d, $WORD key, B_Show show_key);
$WORD B_idict_get(B_idict d, $WORD key, $WORD deflt);
B_Iterator B_idict_keys(B_idict d);
B_Iterator B_idict_values(B_idict d);
B_Iterator B_idict_items(B_idict d);
// The entries of a, with the values of b for the keys that both have, and
// then the entries of b with other keys
B_idict B_idict_or(B_idict a, B_idict b);
// The entries of a whose key is in b
B_idict B_idict_and(B_idict a, B_idict b);
// The entries of a whose key is not in b
B_idict B_idict_sub(B_idict a, B_idict b);
// The entries of a whose key is not in b, and then those of b whose key is
// not in a
B_idict B_idict_xor(B_idict a, B_idict b);
// Formatting uses the element Show witnesses, independently of stored hashing.
B_str B_idict_str(B_idict self, B_Show keys, B_Show values);

// Iterators over idicts ///////////////////////////////////////////////////////

typedef struct B_IteratorD_idict *B_IteratorD_idict;

struct B_IteratorD_idictG_class {
    char *$name;
    GC_word $GCdescr;
    int $class_id;
    $SuperG_class $superclass;
    void (*__init__)(B_IteratorD_idict, B_idict);
    void (*__serialize__)(B_IteratorD_idict, $Serial$state);
    B_IteratorD_idict (*__deserialize__)(B_IteratorD_idict, $Serial$state);
    bool (*__next__)(B_IteratorD_idict, $WORD *);
};

// The iterators over keys, values and items differ in their class only. The
// entries of src have positions in the order of iteration. nxt is the position
// of the next one, and end is the one after the last. Up to position run_end,
// the entry at position i is the one that leaf holds for it, or else entry i of
// the entries at base. Both are addresses, not traced, as src holds the
// objects. leaf is 0 where no entry up to run_end differs from those at base.
struct B_IteratorD_idict {
    struct B_IteratorD_idictG_class *$class;
    B_idict src;
    int64_t nxt;
    int64_t end;
    int64_t run_end;
    uintptr_t base;
    uintptr_t leaf;
};
#define B_IteratorD_idictG_GCFIELDS(F, X)     \
    F(struct B_IteratorD_idict, src, X)       \
    F(struct B_IteratorD_idict, nxt, X)       \
    F(struct B_IteratorD_idict, end, X)       \
    F(struct B_IteratorD_idict, run_end, X)   \
    F(struct B_IteratorD_idict, base, X)      \
    F(struct B_IteratorD_idict, leaf, X)
ACTON_GC_CHECK_FIELDS(struct B_IteratorD_idict, B_IteratorD_idictG_GCFIELDS, 1);

extern struct B_IteratorD_idictG_class B_IteratorD_idict_keysG_methods;
extern struct B_IteratorD_idictG_class B_IteratorD_idict_valuesG_methods;
extern struct B_IteratorD_idictG_class B_IteratorD_idict_itemsG_methods;
// Set every field but $class. The functions below, which generated code calls
// for a loop, set that last, so that the compiler knows what __next__ is.
void B_idict_iter_start(B_IteratorD_idict iter, B_idict src);
static inline B_Iterator B_idict_keys_init(B_IteratorD_idict iter, B_idict src) {
    B_idict_iter_start(iter, src);
    iter->$class = &B_IteratorD_idict_keysG_methods;
    return (B_Iterator)iter;
}
static inline B_Iterator B_idict_values_init(B_IteratorD_idict iter, B_idict src) {
    B_idict_iter_start(iter, src);
    iter->$class = &B_IteratorD_idict_valuesG_methods;
    return (B_Iterator)iter;
}
static inline B_Iterator B_idict_items_init(B_IteratorD_idict iter, B_idict src) {
    B_idict_iter_start(iter, src);
    iter->$class = &B_IteratorD_idict_itemsG_methods;
    return (B_Iterator)iter;
}

// idict.zig and hash_tree.zig mirror these C layouts and constants
_Static_assert(IDICT_ID == 72, "idict.zig: class id");
_Static_assert(offsetof(struct B_IteratorD_idict, src) == 8, "hash_tree.zig: Iter");
_Static_assert(offsetof(struct B_IteratorD_idict, nxt) == 16, "hash_tree.zig: Iter");
_Static_assert(offsetof(struct B_IteratorD_idict, end) == 24, "hash_tree.zig: Iter");
_Static_assert(offsetof(struct B_IteratorD_idict, run_end) == 32, "hash_tree.zig: Iter");
_Static_assert(offsetof(struct B_IteratorD_idict, base) == 40, "hash_tree.zig: Iter");
_Static_assert(offsetof(struct B_IteratorD_idict, leaf) == 48, "hash_tree.zig: Iter");
_Static_assert(offsetof(struct B_IMappingD_idict, W_HashableD_AD_IMappingD_idict) == 40, "idict.zig: MappingWitness");
_Static_assert(offsetof(struct B_IIndexedD_IMappingD_idict, W_ShowD_AD_IIndexed) == 16, "dict.zig: IndexedWitness");
_Static_assert(offsetof(struct B_OrdD_idict, W_EqD_BD_OrdD_idict) == 16, "dict.zig: OrdWitness");
_Static_assert(offsetof(struct B_ShowD_idict, W_ShowD_AD_ShowD_idict) == 16, "dict.zig: ShowWitness");
_Static_assert(offsetof(struct B_ShowD_idict, W_ShowD_BD_ShowD_idict) == 24, "dict.zig: ShowWitness");
