#pragma once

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
B_Iterator $bitarrayD_U_iter_init(B_IteratorD_bitarray iter, B_bitarray src);

// Raw entry points selected by the compiler for direct bitarray operations.
// They preserve bounds checks while avoiding virtual method dispatch.
bool $bitarrayD_U__getitem__(B_bitarray self, int64_t index);
B_NoneType $bitarrayD_U__setitem__(B_bitarray self, int64_t index, bool value);
int64_t $bitarrayD_U__len(B_bitarray self);

// Witness-free formatting and truth workers.
bool B_bitarray_bool(B_bitarray self);
B_str B_bitarray_str(B_bitarray self);
B_str B_bitarray_repr(B_bitarray self);
