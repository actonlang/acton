typedef struct $table_struct *$table;

/*
 * Common storage shared by dict and idict. Hashable is installed once by the
 * constructor, retained by freeze(), and serialized with the container.
 * Keep the concrete structures: C runtime clients access dict fields directly.
 * dict.c uses B_dict_base so the hash-table implementation is independent of
 * the public mutability wrapper.
 */
typedef struct B_dict_base *B_dict_base;

struct __attribute__((__may_alias__)) B_dict_base {
    $SuperG_class $class;
    B_Hashable hashwit;             // key hashing/equality policy, set at construction
    int64_t numelements;
    $table table;
};

struct B_dict {
    struct B_dictG_class *$class;
    B_Hashable hashwit;             // key hashing/equality policy, set at construction
    int64_t numelements;            // nr of elements in dictionary
    $table table;                   // the hashtable
};
#define B_dictG_GCFIELDS(F, X)       \
    F(struct B_dict, hashwit, X)     \
    F(struct B_dict, numelements, X) \
    F(struct B_dict, table, X)
ACTON_GC_CHECK_FIELDS(struct B_dict, B_dictG_GCFIELDS, 1);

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

_Static_assert(sizeof(struct B_dict_base) == sizeof(struct B_dict),
               "generic dict and dict must have the same size");
_Static_assert(sizeof(struct B_dict_base) == sizeof(struct B_idict),
               "generic dict and idict must have the same size");
_Static_assert(offsetof(struct B_dict_base, numelements) == offsetof(struct B_dict, numelements),
               "generic dict and dict must have the same element-count offset");
_Static_assert(offsetof(struct B_dict_base, numelements) == offsetof(struct B_idict, numelements),
               "generic dict and idict must have the same element-count offset");
_Static_assert(offsetof(struct B_dict_base, table) == offsetof(struct B_dict, table),
               "generic dict and dict must have the same table offset");
_Static_assert(offsetof(struct B_dict_base, table) == offsetof(struct B_idict, table),
               "generic dict and idict must have the same table offset");

_Static_assert(offsetof(struct B_dict_base, hashwit) == offsetof(struct B_dict, hashwit),
               "generic dict and dict must have the same Hashable offset");
_Static_assert(offsetof(struct B_dict_base, hashwit) == offsetof(struct B_idict, hashwit),
               "generic dict and idict must have the same Hashable offset");

// Iterators over dicts ///////////////////////////////////////////////////////

// keys iterator

typedef struct B_IteratorD_dict *B_IteratorD_dict;

struct B_IteratorD_dictG_class {
    char *$name;
    GC_word $GCdescr;
    int $class_id;
    $SuperG_class $superclass;
    void (*__init__)(B_IteratorD_dict, B_dict);
    void (*__serialize__)(B_IteratorD_dict,$Serial$state);
    B_IteratorD_dict (*__deserialize__)(B_IteratorD_dict,$Serial$state);
    bool (*__next__)(B_IteratorD_dict, $WORD *);
};

struct B_IteratorD_dict {
    struct B_IteratorD_dictG_class *$class;
    $WORD src;
    B_dict_base data;
    int nxt;
};
#define B_IteratorD_dictG_GCFIELDS(F, X) \
    F(struct B_IteratorD_dict, src, X)   \
    F(struct B_IteratorD_dict, data, X)  \
    F(struct B_IteratorD_dict, nxt, X)
ACTON_GC_CHECK_FIELDS(struct B_IteratorD_dict, B_IteratorD_dictG_GCFIELDS, 1);

extern struct B_IteratorD_dictG_class  B_IteratorD_dictG_methods;
B_IteratorD_dict B_IteratorD_dictG_new(B_dict);
B_Iterator $dictD_U_keys_init(B_IteratorD_dict iter, $WORD src);

// values iterator

typedef struct B_IteratorD_dict_values *B_IteratorD_dict_values;

struct B_IteratorD_dict_valuesG_class {
    char *$name;
    GC_word $GCdescr;
    int $class_id;
    $SuperG_class $superclass;
    void (*__init__)(B_IteratorD_dict_values, B_dict);
    void (*__serialize__)(B_IteratorD_dict_values,$Serial$state);
    B_IteratorD_dict_values (*__deserialize__)(B_IteratorD_dict_values,$Serial$state);
    bool (*__next__)(B_IteratorD_dict_values, $WORD *);
};

struct B_IteratorD_dict_values {
    struct B_IteratorD_dict_valuesG_class *$class;
    $WORD src;
    B_dict_base data;
    int nxt;
};
#define B_IteratorD_dict_valuesG_GCFIELDS(F, X) \
    F(struct B_IteratorD_dict_values, src, X)   \
    F(struct B_IteratorD_dict_values, data, X)  \
    F(struct B_IteratorD_dict_values, nxt, X)
ACTON_GC_CHECK_FIELDS(struct B_IteratorD_dict_values, B_IteratorD_dict_valuesG_GCFIELDS, 1);

extern struct B_IteratorD_dict_valuesG_class  B_IteratorD_dict_valuesG_methods;
B_IteratorD_dict_values B_IteratorD_dict_valuesG_new(B_dict);
B_Iterator $dictD_U_values_init(B_IteratorD_dict_values iter, $WORD src);

// items iterator

typedef struct B_IteratorD_dict_items *B_IteratorD_dict_items;

struct B_IteratorD_dict_itemsG_class {
    char *$name;
    GC_word $GCdescr;
    int $class_id;
    $SuperG_class $superclass;
    void (*__init__)(B_IteratorD_dict_items, B_dict);
    void (*__serialize__)(B_IteratorD_dict_items,$Serial$state);
    B_IteratorD_dict_items (*__deserialize__)(B_IteratorD_dict_items,$Serial$state);
    bool (*__next__)(B_IteratorD_dict_items, $WORD *);
};

struct B_IteratorD_dict_items {
    struct B_IteratorD_dict_itemsG_class *$class;
    $WORD src;
    B_dict_base data;
    int nxt;
};
#define B_IteratorD_dict_itemsG_GCFIELDS(F, X) \
    F(struct B_IteratorD_dict_items, src, X)   \
    F(struct B_IteratorD_dict_items, data, X)  \
    F(struct B_IteratorD_dict_items, nxt, X)
ACTON_GC_CHECK_FIELDS(struct B_IteratorD_dict_items, B_IteratorD_dict_itemsG_GCFIELDS, 1);

extern struct B_IteratorD_dict_itemsG_class  B_IteratorD_dict_itemsG_methods;
B_IteratorD_dict_items B_IteratorD_dict_itemsG_new(B_dict);
B_Iterator $dictD_U_items_init(B_IteratorD_dict_items iter, $WORD src);


// Shared operations used directly by generated code and by protocol wrappers.
bool B_dict_base_contains(B_dict_base, $WORD);
$WORD B_dict_base_getitem(B_dict_base, $WORD, B_Show);
$WORD B_dict_base_get(B_dict_base, $WORD, $WORD);
$WORD B_dict_base_pop(B_dict_base, $WORD, $WORD);
B_NoneType B_dict_base_setitem(B_dict_base, $WORD, $WORD);
B_NoneType B_dict_base_delitem(B_dict_base, $WORD);
B_NoneType B_dict_base_update(B_dict_base, B_Iterable, $WORD);
B_tuple B_dict_base_popitem(B_dict_base);
$WORD B_dict_base_setdefault(B_dict_base, $WORD, $WORD);
B_Iterator B_dict_base_key_iterator(B_dict_base);
B_Iterator B_dict_base_values_iterator(B_dict_base);
B_Iterator B_dict_base_items_iterator(B_dict_base);

// Native operations use the Hashable witness stored in the dictionary.
static inline __attribute__((always_inline)) void B_dictD_setitem(B_dict dict, $WORD key, $WORD value) {
    B_dict_base_setitem((B_dict_base)dict, key, value);
}
$WORD B_dictD_get(B_dict dict, $WORD key, $WORD deflt);

// Witness-free length getters used by generated code.
static inline int64_t $dictD_U__len(B_dict self) {
    return (int64_t)self->numelements;
}
static inline int64_t $idictD_U__len(B_idict self) {
    return (int64_t)self->numelements;
}

// Formatting uses the element Show witnesses, independently of stored hashing.
bool B_dict_bool(B_dict self);
bool B_idict_bool(B_idict self);
B_str B_idict_str(B_idict self, B_Show keys, B_Show values);

B_str B_dict_base_str(B_dict_base self, B_Show keys, B_Show values);
