#pragma once
#include "vec8_raw.h"

// The builtin array, an unboxed array of ints or floats of fixed length.
// array.zig has its constructor, __init__, serialization, str, iterator
// class and witness methods. What C needs inline is here: the structs, the
// checked element access, the length and the iteration of a for loop in
// generated C. The witness methods in array.zig do the same: keep the two in
// step.

enum B_array_kind {
    B_ARRAY_INT,
    B_ARRAY_FLOAT
};

struct B_array {
    struct B_arrayG_class *$class;
    void *data;
    enum B_array_kind kind;
    int64_t length;
};
#define B_arrayG_GCFIELDS(F, X)  \
    F(struct B_array, data, X)   \
    F(struct B_array, kind, X)   \
    F(struct B_array, length, X)
ACTON_GC_CHECK_FIELDS(struct B_array, B_arrayG_GCFIELDS, 1);

// Iterators over arrays yield boxed elements in index order.
typedef struct B_IteratorD_array *B_IteratorD_array;

struct B_IteratorD_arrayG_class {
    char *$name;
    GC_word $GCdescr;
    int $class_id;
    $SuperG_class $superclass;
    void (*__init__)(B_IteratorD_array, B_array);
    void (*__serialize__)(B_IteratorD_array, $Serial$state);
    B_IteratorD_array (*__deserialize__)(B_IteratorD_array, $Serial$state);
    bool (*__next__)(B_IteratorD_array, $WORD *);
};

struct B_IteratorD_array {
    struct B_IteratorD_arrayG_class *$class;
    B_array src;
    int64_t next;
};
#define B_IteratorD_arrayG_GCFIELDS(F, X) \
    F(struct B_IteratorD_array, src, X)   \
    F(struct B_IteratorD_array, next, X)
ACTON_GC_CHECK_FIELDS(struct B_IteratorD_array, B_IteratorD_arrayG_GCFIELDS, 1);

extern struct B_IteratorD_arrayG_class B_IteratorD_arrayG_methods;
B_IteratorD_array B_IteratorD_arrayG_new(B_array src);

// Generated code calls this for a loop. It sets $class last, so that the
// compiler knows what __next__ is.
static inline B_Iterator $arrayD_U_iter_init(B_IteratorD_array iter, B_array src) {
    iter->src = src;
    iter->next = 0;
    iter->$class = &B_IteratorD_arrayG_methods;
    return (B_Iterator)iter;
}

// Raw iteration workers selected for loops over a concretely typed array.
// The generic __next__ of the iterator class boxes.
static inline bool $arrayD_U__next_int(B_IteratorD_array self, int64_t *out) {
    if (self->next >= self->src->length)
        return false;
    *out = ((int64_t *)self->src->data)[self->next++];
    return true;
}

static inline bool $arrayD_U__next_float(B_IteratorD_array self, double *out) {
    if (self->next >= self->src->length)
        return false;
    *out = ((double *)self->src->data)[self->next++];
    return true;
}

// Raw entry points selected by the compiler when the element type is known.
// They preserve bounds checks while avoiding the boxed generic method ABI.
_Noreturn void B_array_index_error(int64_t index) __attribute__((cold, noinline));

static inline __attribute__((always_inline))
int64_t B_array_checked_index(B_array self, int64_t index) {
    if (index < 0 || index >= self->length)
        B_array_index_error(index);
    return index;
}

static inline int64_t $arrayD_U__getitem_int(B_array self, int64_t index) {
    index = B_array_checked_index(self, index);
    return ((int64_t *)self->data)[index];
}

static inline B_NoneType $arrayD_U__setitem_int(B_array self, int64_t index, int64_t value) {
    index = B_array_checked_index(self, index);
    ((int64_t *)self->data)[index] = value;
    return B_None;
}

static inline int64_t $arrayD_U__len(B_array self) {
    return self->length;
}

static inline
double $arrayD_U__getitem_float(B_array self, int64_t index) {
    index = B_array_checked_index(self, index);
    return ((double *)self->data)[index];
}

static inline
acton_vec8 $arrayD_U_load8_float(B_array self, int64_t start) {
    // Test the whole span without forming start + 7, even on invalid input.
    // A partial span fails at the first unreadable element.
    if (start < 0 || start > self->length - 8)
        B_array_index_error(start < 0 || start >= self->length ? start : self->length);
    acton_vec8 lanes;
    __builtin_memcpy(&lanes, (const double *)self->data + start, sizeof lanes);
    return lanes;
}

static inline
B_NoneType $arrayD_U__setitem_float(B_array self, int64_t index, double value) {
    index = B_array_checked_index(self, index);
    ((double *)self->data)[index] = value;
    return B_None;
}

// Preserve the checked loop's writes up to the first failing lane.
static __attribute__((cold, noinline, unused))
void B_array_store8_partial(B_array self, int64_t start, acton_vec8 lanes) {
    for (int64_t k = 0; k < 8; ++k)
        $arrayD_U__setitem_float(self, start + k, lanes[k]);
}

static inline
void $arrayD_U_store8_float(B_array self, int64_t start, acton_vec8 lanes) {
    if (start < 0 || start > self->length - 8) {
        B_array_store8_partial(self, start, lanes);
        return;
    }
    __builtin_memcpy((double *)self->data + start, &lanes, sizeof lanes);
}

// Checked generic access for native library code using a known element type.
$WORD B_arrayD___getitem__(B_array self, int64_t index);
B_NoneType B_arrayD___setitem__(B_array self, int64_t index, $WORD value);

// The methods of the class, which the generated closures.inc names
void B_arrayD___serialize__(B_array self, $Serial$state state);
B_array B_arrayD___deserialize__(B_array self, $Serial$state state);

// FixedArray of std.fixedarray, whose struct only the module's header has,
// in std/src/fixedarray.ext.zig
struct stdQ_fixedarrayQ_FixedArray;
double $fixedarrayD_U__getitem_float(struct stdQ_fixedarrayQ_FixedArray *self, int64_t index);
B_array $fixedarrayD_U_try_storage(struct stdQ_fixedarrayQ_FixedArray *self);
struct stdQ_fixedarrayQ_FixedArray *$fixedarray8_box(const double *values);
void $fixedarray8_unbox(struct stdQ_fixedarrayQ_FixedArray *value, double *values);

// A new FixedArray of the eight floats of value, and the eight floats of a
// FixedArray. The Zig takes them by pointer, as Zig need not pass a vector
// as clang passes acton_vec8.
static inline struct stdQ_fixedarrayQ_FixedArray *toB_FixedArray8Float(acton_vec8 value) {
    return $fixedarray8_box((const double *)&value);
}

static inline acton_vec8 fromB_FixedArray8Float(struct stdQ_fixedarrayQ_FixedArray *value) {
    acton_vec8 values;
    $fixedarray8_unbox(value, (double *)&values);
    return values;
}

static inline double $fixedarray8_index(acton_vec8 value, int64_t index) {
    if (index < 0 || index >= 8)
        B_array_index_error(index);
    return value[index];
}

static inline acton_vec8 $fixedarray8_make(double a0, double a1, double a2, double a3,
                                         double a4, double a5, double a6, double a7) {
    return B_vec8_make(a0, a1, a2, a3, a4, a5, a6, a7);
}

// Formatting uses the element Show witnesses, independently of stored hashing.
bool B_array_bool(B_array self);
B_str B_array_str(B_array self, B_Show elements);
