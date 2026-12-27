#pragma once

// The builtin bitset, a set of the ints from 0 to its capacity less one, a
// bit for each, packed 64 to a word, that keeps the number of its elements.
// bitset.zig has its constructor, __init__, set operations, serialization,
// str, iterator class and witness methods. What C needs inline is here: the
// structs, membership, add, discard, the length and the start of a for loop
// in generated C. The witness methods in bitset.zig do the same: keep the
// two in step.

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

// Generated code calls this for a loop. It sets $class last, so that the
// compiler knows what __next__ is.
static inline B_Iterator $bitsetD_U_iter_init(B_IteratorD_bitset iter, B_bitset src) {
    iter->src = src;
    iter->next = 0;
    iter->$class = &B_IteratorD_bitsetG_methods;
    return (B_Iterator)iter;
}

// Raw entry points selected by the compiler for operations on a concrete
// bitset. The Set[int] witness methods retain their ordinary boxed ABI.
static inline bool $bitsetD_U__contains__(B_bitset self, int64_t elem) {
    if (elem < 0 || elem >= self->capacity)
        return false;
    uint64_t bit = (uint64_t)elem;
    return (self->data[bit >> 6] >> (bit & 63)) & UINT64_C(1);
}

static inline bool $bitsetD_U__containsnot__(B_bitset self, int64_t elem) {
    return !$bitsetD_U__contains__(self, elem);
}

// The ValueError of an element outside the universe
extern struct B_ValueError B_bitset_element_error;

static inline B_NoneType $bitsetD_U_add(B_bitset self, int64_t elem) {
    if (elem < 0 || elem >= self->capacity)
        RAISE_EXC(&B_bitset_element_error);
    uint64_t bit = (uint64_t)elem;
    uint64_t *word = &self->data[bit >> 6];
    uint64_t mask = UINT64_C(1) << (bit & 63);
    if (!(*word & mask)) {
        *word |= mask;
        self->count++;
    }
    return B_None;
}

static inline B_NoneType $bitsetD_U_discard(B_bitset self, int64_t elem) {
    if (elem >= 0 && elem < self->capacity) {
        uint64_t bit = (uint64_t)elem;
        uint64_t *word = &self->data[bit >> 6];
        uint64_t mask = UINT64_C(1) << (bit & 63);
        if (*word & mask) {
            *word &= ~mask;
            self->count--;
        }
    }
    return B_None;
}

// Witness-free length getters used by generated code.
static inline int64_t $bitsetD_U__len(B_bitset self) {
    return (int64_t)self->count;
}

// The methods of the class, which the generated closures.inc names
void B_bitsetD___serialize__(B_bitset self, $Serial$state state);
B_bitset B_bitsetD___deserialize__(B_bitset self, $Serial$state state);

// Witness-free formatting and truth workers.
bool B_bitset_bool(B_bitset self);
B_str B_bitset_str(B_bitset self);
B_str B_bitset_repr(B_bitset self);
