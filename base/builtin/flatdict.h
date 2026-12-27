#pragma once

typedef struct B_flatdict_table B_flatdict_table;

struct B_flatdict {
    struct B_flatdictG_class *$class;
    B_Hashable hashwit;
    B_flatdict_table *table;
    size_t numelements;
};
#define B_flatdictG_GCFIELDS(F, X)       \
    F(struct B_flatdict, hashwit, X)     \
    F(struct B_flatdict, table, X)       \
    F(struct B_flatdict, numelements, X)
ACTON_GC_CHECK_FIELDS(struct B_flatdict, B_flatdictG_GCFIELDS, 1);

// An iterator of a flatdict. One bucket cursor serves all three views,
// by kind. registration.zig mirrors it.
enum B_flatdict_iter_kind { FLATDICT_KEYS, FLATDICT_VALUES, FLATDICT_ITEMS };

typedef struct {
    struct B_IteratorG_class *$class;
    B_flatdict source;
    size_t cursor;
    enum B_flatdict_iter_kind kind;
} B_flatdict_iter;
#define B_flatdict_iterG_GCFIELDS(F, X) \
    F(B_flatdict_iter, source, X)       \
    F(B_flatdict_iter, cursor, X)       \
    F(B_flatdict_iter, kind, X)
ACTON_GC_CHECK_FIELDS(B_flatdict_iter, B_flatdict_iterG_GCFIELDS, 1);

extern struct B_IteratorG_class B_flatdict_iterator_methods;

// Fills the classes of the tables of flatdicts, which $register_builtin calls
void B_flatdict_register_tables(void);

// Direct workers for calls with a statically known flatdict receiver.
static inline int64_t $flatdictD_U__len(B_flatdict self) {
    return (int64_t)self->numelements;
}

$WORD B_flatdict_get(B_flatdict self, $WORD key, $WORD fallback);
B_NoneType B_flatdict_setitem(B_flatdict self, $WORD key, $WORD value);
B_NoneType B_flatdict_delitem(B_flatdict self, $WORD key);
