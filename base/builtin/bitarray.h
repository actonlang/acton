#pragma once

// The builtin bitarray, an array of bools of fixed length, packed 64 to a
// word, that keeps the number of its true bits. bitarray.zig has its
// constructor, __init__, logical operations, serialization, str, iterator
// class and witness methods. What C needs inline is here: the structs, the
// checked element access, the length and the start of a for loop in
// generated C. The witness methods in bitarray.zig do the same: keep the two
// in step.

struct B_bitarray {
    struct B_bitarrayG_class *$class;
    uint64_t *data;
    int64_t length;
    int64_t count;
};
#define B_bitarrayG_GCFIELDS(F, X)  \
    F(struct B_bitarray, data, X)   \
    F(struct B_bitarray, length, X) \
    F(struct B_bitarray, count, X)
ACTON_GC_CHECK_FIELDS(struct B_bitarray, B_bitarrayG_GCFIELDS, 1);

// Iterators over bitarrays yield every Boolean element in index order.
typedef struct B_IteratorD_bitarray *B_IteratorD_bitarray;

struct B_IteratorD_bitarrayG_class {
    char *$name;
    GC_word $GCdescr;
    int $class_id;
    $SuperG_class $superclass;
    void (*__init__)(B_IteratorD_bitarray, B_bitarray);
    void (*__serialize__)(B_IteratorD_bitarray, $Serial$state);
    B_IteratorD_bitarray (*__deserialize__)(B_IteratorD_bitarray, $Serial$state);
    bool (*__next__)(B_IteratorD_bitarray, $WORD *);
};

struct B_IteratorD_bitarray {
    struct B_IteratorD_bitarrayG_class *$class;
    B_bitarray src;
    int64_t next;
};
#define B_IteratorD_bitarrayG_GCFIELDS(F, X) \
    F(struct B_IteratorD_bitarray, src, X)   \
    F(struct B_IteratorD_bitarray, next, X)
ACTON_GC_CHECK_FIELDS(struct B_IteratorD_bitarray, B_IteratorD_bitarrayG_GCFIELDS, 1);

extern struct B_IteratorD_bitarrayG_class B_IteratorD_bitarrayG_methods;
B_IteratorD_bitarray B_IteratorD_bitarrayG_new(B_bitarray src);

// Generated code calls this for a loop. It sets $class last, so that the
// compiler knows what __next__ is.
static inline B_Iterator $bitarrayD_U_iter_init(B_IteratorD_bitarray iter, B_bitarray src) {
    iter->src = src;
    iter->next = 0;
    iter->$class = &B_IteratorD_bitarrayG_methods;
    return (B_Iterator)iter;
}

// Raw entry points selected by the compiler for direct bitarray operations.
// They preserve bounds checks while avoiding virtual method dispatch.
_Noreturn void B_bitarray_index_error(int64_t index) __attribute__((cold, noinline));

static inline __attribute__((always_inline))
int64_t B_bitarray_checked_index(B_bitarray self, int64_t index) {
    if (index < 0 || index >= self->length)
        B_bitarray_index_error(index);
    return index;
}

static inline bool $bitarrayD_U__getitem__(B_bitarray self, int64_t index) {
    index = B_bitarray_checked_index(self, index);
    uint64_t word = self->data[(uint64_t)index >> 6];
    return (word >> ((uint64_t)index & 63)) & UINT64_C(1);
}

static inline B_NoneType $bitarrayD_U__setitem__(B_bitarray self, int64_t index, bool value) {
    index = B_bitarray_checked_index(self, index);
    uint64_t *word = &self->data[(uint64_t)index >> 6];
    uint64_t mask = UINT64_C(1) << ((uint64_t)index & 63);
    bool old = (*word & mask) != 0;
    if (value)
        *word |= mask;
    else
        *word &= ~mask;
    if (old != value)
        self->count += value ? 1 : -1;
    return B_None;
}

static inline int64_t $bitarrayD_U__len(B_bitarray self) {
    return self->length;
}

// The methods of the class, which the generated closures.inc names
void B_bitarrayD___serialize__(B_bitarray self, $Serial$state state);
B_bitarray B_bitarrayD___deserialize__(B_bitarray self, $Serial$state state);

// Witness-free formatting and truth workers.
bool B_bitarray_bool(B_bitarray self);
B_str B_bitarray_str(B_bitarray self);
B_str B_bitarray_repr(B_bitarray self);
