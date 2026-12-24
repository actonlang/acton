#pragma once

struct B_bitset {
    struct B_bitsetG_class *$class;
    uint64_t *data;
    int64_t capacity;
    int64_t count;
    uint64_t pop_cursor;
};
#define B_bitsetG_GCFIELDS(F, X)      \
    F(struct B_bitset, data, X)       \
    F(struct B_bitset, capacity, X)   \
    F(struct B_bitset, count, X)      \
    F(struct B_bitset, pop_cursor, X)
ACTON_GC_CHECK_FIELDS(struct B_bitset, B_bitsetG_GCFIELDS, 1);

// Iterators over bitsets yield the contained integer elements in increasing order.
typedef struct B_IteratorD_bitset *B_IteratorD_bitset;

struct B_IteratorD_bitsetG_class {
    char *$name;
    GC_word $GCdescr;
    int $class_id;
    $SuperG_class $superclass;
    void (*__init__)(B_IteratorD_bitset, B_bitset);
    void (*__serialize__)(B_IteratorD_bitset, $Serial$state);
    B_IteratorD_bitset (*__deserialize__)(B_IteratorD_bitset, $Serial$state);
    bool (*__next__)(B_IteratorD_bitset, $WORD *);
};

struct B_IteratorD_bitset {
    struct B_IteratorD_bitsetG_class *$class;
    B_bitset src;
    uint64_t next;
};
#define B_IteratorD_bitsetG_GCFIELDS(F, X) \
    F(struct B_IteratorD_bitset, src, X)   \
    F(struct B_IteratorD_bitset, next, X)
ACTON_GC_CHECK_FIELDS(struct B_IteratorD_bitset, B_IteratorD_bitsetG_GCFIELDS, 1);

extern struct B_IteratorD_bitsetG_class B_IteratorD_bitsetG_methods;
B_IteratorD_bitset B_IteratorD_bitsetG_new(B_bitset src);
B_Iterator $bitsetD_U_iter_init(B_IteratorD_bitset iter, B_bitset src);

// Raw entry points selected by the compiler for operations on a concrete
// bitset. The Set[int] witness methods retain their ordinary boxed ABI.
bool $bitsetD_U__contains__(B_bitset self, int64_t elem);
bool $bitsetD_U__containsnot__(B_bitset self, int64_t elem);
B_NoneType $bitsetD_U_add(B_bitset self, int64_t elem);
B_NoneType $bitsetD_U_discard(B_bitset self, int64_t elem);

// Witness-free length getters used by generated code.
static inline int64_t $bitsetD_U__len(B_bitset self) {
    return (int64_t)self->count;
}

// Witness-free formatting and truth workers.
bool B_bitset_bool(B_bitset self);
B_str B_bitset_str(B_bitset self);
B_str B_bitset_repr(B_bitset self);
