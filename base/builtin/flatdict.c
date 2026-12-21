/*
 * Copyright (C) 2019-2021 Data Ductus AB
 *
 * Redistribution and use in source and binary forms, with or without modification, are permitted provided that the following conditions are met:
 *
 * 1. Redistributions of source code must retain the above copyright notice, this list of conditions and the following disclaimer.
 *
 * 2. Redistributions in binary form must reproduce the above copyright notice, this list of conditions and the following disclaimer in the documentation and/or other materials provided with the distribution.
 *
 * 3. Neither the name of the copyright holder nor the names of its contributors may be used to endorse or promote products derived from this software without specific prior written permission.
 *
 * THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDERS AND CONTRIBUTORS "AS IS" AND ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT LIMITED TO, THE IMPLIED WARRANTIES OF MERCHANTABILITY AND FITNESS FOR A PARTICULAR PURPOSE ARE DISCLAIMED. IN NO EVENT SHALL THE COPYRIGHT HOLDER OR CONTRIBUTORS BE LIABLE FOR ANY DIRECT, INDIRECT, INCIDENTAL, SPECIAL, EXEMPLARY, OR CONSEQUENTIAL DAMAGES (INCLUDING, BUT NOT LIMITED TO, PROCUREMENT OF SUBSTITUTE GOODS OR SERVICES; LOSS OF USE, DATA, OR PROFITS; OR BUSINESS INTERRUPTION) HOWEVER CAUSED AND ON ANY THEORY OF LIABILITY, WHETHER IN CONTRACT, STRICT LIABILITY, OR TORT (INCLUDING NEGLIGENCE OR OTHERWISE) ARISING IN ANY WAY OUT OF THE USE OF THIS SOFTWARE, EVEN IF ADVISED OF THE POSSIBILITY OF SUCH DAMAGE.
 */

typedef struct {
    uint64_t hash;
    $WORD key;
    $WORD value;
} B_flatdict_entry;

// A table is an object of the class kind, of the class of its size in
// B_flatdict_tableG_classes
struct B_flatdict_table {
    struct $TableG_class *$class;
    size_t reserved;
    size_t size;
    B_flatdict_entry buckets[];
};

// A bucket can hold B_None as either key or value. An empty bucket holds
// NULL as its key.
#define FLATDICT_EMPTY (($WORD)1)
#define FLATDICT_MIN_BUCKETS 4

// The classes of the tables of 2^i buckets. The collector marks the keys and
// values of the buckets of a small table by the bitmap descriptor of its
// class, and of a larger one by B_flatdict_table_scan.
struct $TableG_class B_flatdict_tableG_classes[64];

static struct GC_ms_entry *B_flatdict_table_scan(GC_word *addr, struct GC_ms_entry *top,
                                                 struct GC_ms_entry *lim, GC_word env) {
    B_flatdict_table *table = (B_flatdict_table *)addr;
    return acton_gc_scan_entries(addr, table->$class->$GCdescr, table->buckets,
                                 env, table->size, &acton_gc_hash_key_value, top, lim);
}

static void B_flatdict_register_tables(void) {
    $TableG_init_classes(B_flatdict_tableG_classes, "flatdict table", B_flatdict_table_scan);
    for (size_t size = FLATDICT_MIN_BUCKETS;; size *= 2) {
        GC_word descr = acton_gc_entries_descriptor(offsetof(B_flatdict_table, buckets) / sizeof(GC_word),
                                                    size, &acton_gc_hash_key_value);
        if (descr == 0)
            break;
        B_flatdict_tableG_classes[__builtin_ctzll(size)].$GCdescr = descr;
    }
}

static struct B_MemoryError B_flatdict_allocation_error =
    STATIC_EXCEPTION(B_MemoryError, "flatdict allocation failed");
static struct B_ValueError B_flatdict_reserve_error =
    STATIC_EXCEPTION(B_ValueError, "flatdict.reserve requires a nonnegative entry count");
static struct B_ValueError B_flatdict_serialization_error =
    STATIC_EXCEPTION(B_ValueError, "invalid serialized flatdict");

static size_t B_flatdict_bucket_limit(void) {
    return (SIZE_MAX - sizeof(B_flatdict_table)) / sizeof(B_flatdict_entry);
}

static size_t B_flatdict_bucket_count(uint64_t entries) {
    size_t size = FLATDICT_MIN_BUCKETS;
    while (entries > 2 * size / 3) {
        if (size > B_flatdict_bucket_limit() / 2)
            RAISE_EXC(&B_flatdict_allocation_error);
        size *= 2;
    }
    return size;
}

static B_flatdict_table *B_flatdict_alloc_table(size_t size, size_t reserved) {
    B_flatdict_table *table = $TableG_new(sizeof(*table) + size * sizeof(table->buckets[0]),
                                          &B_flatdict_tableG_classes[__builtin_ctzll(size)]);
    table->size = size;
    table->reserved = reserved;
    // The table is cleared, which leaves the values of the buckets to set
    for (size_t i = 0; i < size; i++)
        table->buckets[i].value = FLATDICT_EMPTY;
    return table;
}

static size_t B_flatdict_empty_bucket(B_flatdict_table *table, uint64_t hash) {
    size_t mask = table->size - 1;
    size_t bucket = hash & mask;
    while (table->buckets[bucket].value != FLATDICT_EMPTY)
        bucket = (bucket + 1) & mask;
    return bucket;
}

static void B_flatdict_rebuild(B_flatdict self, size_t size, size_t reserved) {
    B_flatdict_table *table = B_flatdict_alloc_table(size, reserved);
    // Read after the allocation, as in B_dict_rebuild
    B_flatdict_table *old = self->table;
    if (old) {
        for (size_t i = 0; i < old->size; i++) {
            B_flatdict_entry *entry = &old->buckets[i];
            if (entry->value != FLATDICT_EMPTY)
                table->buckets[B_flatdict_empty_bucket(table, entry->hash)] = *entry;
        }
    }
    ACTON_STORE(self, self->table, table);
}

static void B_flatdict_resize(B_flatdict self) {
    size_t reserved = self->table ? self->table->reserved : 0;
    // Leave room for roughly twice the live entries at the two-thirds threshold.
    size_t size = B_flatdict_bucket_count(2 * self->numelements);
    B_flatdict_rebuild(self, size < reserved ? reserved : size, reserved);
}

B_NoneType B_flatdictD_reserve(B_flatdict self, int64_t n) {
    if (n < 0)
        RAISE_EXC(&B_flatdict_reserve_error);
    if (n == 0)
        return B_None;

    size_t size = B_flatdict_bucket_count((uint64_t)n);
    B_flatdict_table *table = self->table;
    if (!table || table->size < size)
        B_flatdict_rebuild(self, size, size);
    else if (table->reserved < size)
        table->reserved = size;
    return B_None;
}

static inline __attribute__((always_inline))
size_t B_flatdict_probe(B_flatdict self, uint64_t hash, $WORD key, B_flatdict_entry **found) {
    B_flatdict_table *table = self->table;
    if (!table) {
        *found = NULL;
        return SIZE_MAX;
    }
    size_t mask = table->size - 1;
    size_t bucket = hash & mask;
    B_Hashable wit = self->hashwit;
    for (;;) {
        B_flatdict_entry *entry = &table->buckets[bucket];
        if (entry->value == FLATDICT_EMPTY) {
            *found = NULL;
            return bucket;
        }
        if (entry->hash == hash &&
            (entry->key == key || wit->$class->__eq__(wit, key, entry->key))) {
            *found = entry;
            return bucket;
        }
        bucket = (bucket + 1) & mask;
    }
}

static B_flatdict_entry *B_flatdict_find(B_flatdict self, $WORD key) {
    if (!self->table)
        return NULL;
    B_flatdict_entry *found;
    B_flatdict_probe(self, B_hash(self->hashwit, key), key, &found);
    return found;
}

$WORD B_flatdict_get(B_flatdict self, $WORD key, $WORD fallback) {
    B_flatdict_entry *entry = B_flatdict_find(self, key);
    return entry ? entry->value : fallback;
}

static void B_flatdict_insert_at(B_flatdict self, size_t bucket, uint64_t hash,
                                 $WORD key, $WORD value) {
    B_flatdict_table *table = self->table;
    if (!table || self->numelements >= 2 * table->size / 3) {
        B_flatdict_resize(self);
        table = self->table;
        bucket = B_flatdict_empty_bucket(table, hash);
    }
    B_flatdict_entry *entry = &table->buckets[bucket];
    entry->hash = hash;
    ACTON_STORE(table, entry->key, key);
    ACTON_STORE(table, entry->value, value);
    self->numelements++;
}

B_NoneType B_flatdict_setitem(B_flatdict self, $WORD key, $WORD value) {
    uint64_t hash = B_hash(self->hashwit, key);
    B_flatdict_entry *entry;
    size_t bucket = B_flatdict_probe(self, hash, key, &entry);
    if (entry)
        ACTON_STORE(self->table, entry->value, value);
    else
        B_flatdict_insert_at(self, bucket, hash, key, value);
    return B_None;
}

static void B_flatdict_delete_bucket(B_flatdict self, size_t hole) {
    B_flatdict_table *table = self->table;
    size_t mask = table->size - 1;
    for (size_t scan = (hole + 1) & mask;; scan = (scan + 1) & mask) {
        B_flatdict_entry *next = &table->buckets[scan];
        if (next->value == FLATDICT_EMPTY)
            break;
        // Move an entry only if lookup from its home bucket crosses the hole.
        size_t home = next->hash & mask;
        if (((hole - home) & mask) < ((scan - home) & mask)) {
            ACTON_WBAR_RANGE(table, &table->buckets[hole], sizeof(*next));
            table->buckets[hole] = *next;
            hole = scan;
        }
    }
    table->buckets[hole].key = NULL;
    table->buckets[hole].value = FLATDICT_EMPTY;
    self->numelements--;
    if (table->size > FLATDICT_MIN_BUCKETS &&
        10 * self->numelements < table->size && table->size > table->reserved)
        B_flatdict_resize(self);
}

static inline $WORD B_flatdict_pop(B_flatdict self, $WORD key, $WORD fallback) {
    if (!self->numelements)
        return fallback;
    B_flatdict_entry *entry;
    size_t bucket = B_flatdict_probe(self, B_hash(self->hashwit, key), key, &entry);
    if (!entry)
        return fallback;
    $WORD value = entry->value;
    B_flatdict_delete_bucket(self, bucket);
    return value;
}

B_NoneType B_flatdict_delitem(B_flatdict self, $WORD key) {
    B_flatdict_pop(self, key, B_None);
    return B_None;
}

B_NoneType B_flatdictD___init__(B_flatdict self, B_Hashable hashwit, B_Iterable wit, $WORD iterable) {
    ACTON_STORE(self, self->hashwit, hashwit);
    self->numelements = 0;
    self->table = NULL;
    return B_MappingD_flatdictD_update(NULL, self, wit, iterable);
}

B_flatdict B_flatdictG_new(B_Hashable hashwit, B_Iterable wit, $WORD iterable) {
    B_flatdict self = acton_new(sizeof(*self), &B_flatdictG_methods, GC_I_NORMAL);
    B_flatdictD___init__(self, hashwit, wit, iterable);
    return self;
}

// One bucket cursor serves all three iterator views.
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

static B_Iterator B_flatdict_iterator(B_flatdict self, enum B_flatdict_iter_kind kind) {
    B_flatdict_iter *iter = acton_new(sizeof(*iter), &B_flatdict_iterator_methods, GC_I_NORMAL);
    iter->source = self;
    iter->cursor = 0;
    iter->kind = kind;
    return (B_Iterator)iter;
}

static bool B_flatdict_iter_next(B_Iterator self, $WORD *out) {
    B_flatdict_iter *iter = (B_flatdict_iter *)self;
    B_flatdict_table *table = iter->source->table;
    while (table && iter->cursor < table->size) {
        B_flatdict_entry *entry = &table->buckets[iter->cursor++];
        if (entry->value == FLATDICT_EMPTY)
            continue;
        switch (iter->kind) {
        case FLATDICT_KEYS:
            *out = entry->key;
            break;
        case FLATDICT_VALUES:
            *out = entry->value;
            break;
        case FLATDICT_ITEMS:
            *out = $NEWTUPLE(2, entry->key, entry->value);
            break;
        }
        return true;
    }
    return false;
}

// Keep physical bucket positions in the payload so saved iterators can resume.
void B_flatdictD___serialize__(B_flatdict self, $Serial$state state) {
    B_flatdict_table *table = self->table;
    $ROW row = $add_header(FLATDICT_ID, 3, state);
    row->blob[0] = ($WORD)(uintptr_t)self->numelements;
    row->blob[1] = ($WORD)(uintptr_t)(table ? table->size : 0);
    row->blob[2] = ($WORD)(uintptr_t)(table ? table->reserved : 0);
    $step_serialize(self->hashwit, state);
    for (size_t i = 0; table && i < table->size; i++) {
        B_flatdict_entry *entry = &table->buckets[i];
        if (entry->value == FLATDICT_EMPTY) {
            $step_serialize(NULL, state);
        } else {
            $step_serialize(toB_u64(entry->hash), state);
            $step_serialize(entry->key, state);
            $step_serialize(entry->value, state);
        }
    }
}

static bool B_flatdict_valid_bucket_count(size_t size) {
    return size >= FLATDICT_MIN_BUCKETS && size <= B_flatdict_bucket_limit() &&
           (size & (size - 1)) == 0;
}

B_flatdict B_flatdictD___deserialize__(B_flatdict self, $Serial$state state) {
    int64_t index = state->row_no - 1;
    $ROW row = state->row;
    if (!row || row->class_id != FLATDICT_ID || row->blob_size != 3)
        RAISE_EXC(&B_flatdict_serialization_error);

    size_t count = (uintptr_t)row->blob[0];
    size_t size = (uintptr_t)row->blob[1];
    size_t reserved = (uintptr_t)row->blob[2];
    if ((size && !B_flatdict_valid_bucket_count(size)) ||
        (reserved && !B_flatdict_valid_bucket_count(reserved)) ||
        reserved > size || count > 2 * size / 3)
        RAISE_EXC(&B_flatdict_serialization_error);

    if (!self) {
        self = acton_new(sizeof(*self), &B_flatdictG_methods, GC_I_NORMAL);
        B_dictD_setitem(state->done, toB_int(index), self);
    }
    state->row = row->next;
    state->row_no++;
    ACTON_STORE(self, self->hashwit, (B_Hashable)$step_deserialize(state));
    B_flatdict_table *table = size ? B_flatdict_alloc_table(size, reserved) : NULL;
    size_t live = 0;
    for (size_t i = 0; i < size; i++) {
        B_u64 hash = (B_u64)$step_deserialize(state);
        if (!hash)
            continue;
        B_flatdict_entry *entry = &table->buckets[i];
        entry->hash = fromB_u64(hash);
        ACTON_STORE(table, entry->key, $step_deserialize(state));
        ACTON_STORE(table, entry->value, $step_deserialize(state));
        live++;
    }
    if (live != count)
        RAISE_EXC(&B_flatdict_serialization_error);
    self->numelements = count;
    ACTON_STORE(self, self->table, table);
    return self;
}

static void B_flatdict_iter_serialize(B_Iterator self, $Serial$state state) {
    B_flatdict_iter *iter = (B_flatdict_iter *)self;
    $ROW row = $add_header(FLATDICTITERATOR_ID, 2, state);
    row->blob[0] = ($WORD)(uintptr_t)iter->cursor;
    row->blob[1] = ($WORD)(uintptr_t)iter->kind;
    $step_serialize(iter->source, state);
}

static B_Iterator B_flatdict_iter_deserialize(B_Iterator self, $Serial$state state) {
    int64_t index = state->row_no - 1;
    $ROW row = state->row;
    if (!row || row->class_id != FLATDICTITERATOR_ID || row->blob_size != 2 ||
        (uintptr_t)row->blob[1] > FLATDICT_ITEMS)
        RAISE_EXC(&B_flatdict_serialization_error);

    B_flatdict_iter *iter = (B_flatdict_iter *)self;
    if (!iter) {
        iter = acton_new(sizeof(*iter), &B_flatdict_iterator_methods, GC_I_NORMAL);
        B_dictD_setitem(state->done, toB_int(index), iter);
    }
    iter->cursor = (uintptr_t)row->blob[0];
    iter->kind = (uintptr_t)row->blob[1];
    state->row = row->next;
    state->row_no++;
    ACTON_STORE(iter, iter->source, (B_flatdict)$step_deserialize(state));
    return (B_Iterator)iter;
}

struct B_IteratorG_class B_flatdict_iterator_methods = {
    .$name = "B_flatdict_iterator",
    .$class_id = UNASSIGNED,
    .$superclass = ($SuperG_class)&B_IteratorG_methods,
    .__serialize__ = B_flatdict_iter_serialize,
    .__deserialize__ = B_flatdict_iter_deserialize,
    .__next__ = B_flatdict_iter_next
};

// Mapping witness entry points.
B_Iterator B_MappingD_flatdictD___iter__(B_MappingD_flatdict wit, B_flatdict self) {
    return B_flatdict_iterator(self, FLATDICT_KEYS);
}

B_flatdict B_MappingD_flatdictD___fromiter__(B_MappingD_flatdict wit, B_Iterable source, $WORD iterable) {
    return B_flatdictG_new(wit->W_HashableD_AD_MappingD_flatdict, source, iterable);
}

int64_t B_MappingD_flatdictD___len__(B_MappingD_flatdict wit, B_flatdict self) {
    return $flatdictD_U__len(self);
}

bool B_MappingD_flatdictD___contains__(B_MappingD_flatdict wit, B_flatdict self, $WORD key) {
    return B_flatdict_find(self, key) != NULL;
}

bool B_MappingD_flatdictD___containsnot__(B_MappingD_flatdict wit, B_flatdict self, $WORD key) {
    return !B_MappingD_flatdictD___contains__(wit, self, key);
}

$WORD B_MappingD_flatdictD_get(B_MappingD_flatdict wit, B_flatdict self, $WORD key) {
    return B_flatdict_get(self, key, B_None);
}

$WORD B_MappingD_flatdictD_get_def(B_MappingD_flatdict wit, B_flatdict self, $WORD key, $WORD fallback) {
    return B_flatdict_get(self, key, fallback);
}

B_Iterator B_MappingD_flatdictD_keys(B_MappingD_flatdict wit, B_flatdict self) {
    return B_flatdict_iterator(self, FLATDICT_KEYS);
}

B_Iterator B_MappingD_flatdictD_values(B_MappingD_flatdict wit, B_flatdict self) {
    return B_flatdict_iterator(self, FLATDICT_VALUES);
}

B_Iterator B_MappingD_flatdictD_items(B_MappingD_flatdict wit, B_flatdict self) {
    return B_flatdict_iterator(self, FLATDICT_ITEMS);
}

$WORD B_MappingD_flatdictD_pop(B_MappingD_flatdict wit, B_flatdict self, $WORD key) {
    return B_flatdict_pop(self, key, B_None);
}

$WORD B_MappingD_flatdictD_pop_def(B_MappingD_flatdict wit, B_flatdict self, $WORD key, $WORD fallback) {
    return B_flatdict_pop(self, key, fallback);
}

B_NoneType B_MappingD_flatdictD_update(B_MappingD_flatdict wit, B_flatdict self,
                                       B_Iterable source, $WORD iterable) {
    if (source && iterable) {
        B_Iterator iter = source->$class->__iter__(source, iterable);
        $WORD item;
        while (iter->$class->__next__(iter, &item)) {
            B_tuple pair = (B_tuple)item;
            B_flatdict_setitem(self, pair->components[0], pair->components[1]);
        }
    }
    return B_None;
}

B_tuple B_MappingD_flatdictD_popitem(B_MappingD_flatdict wit, B_flatdict self) {
    if (!self->numelements)
        return NULL;
    B_flatdict_table *table = self->table;
    size_t bucket = table->size;
    while (table->buckets[--bucket].value == FLATDICT_EMPTY)
        ;
    B_flatdict_entry *entry = &table->buckets[bucket];
    B_tuple result = $NEWTUPLE(2, entry->key, entry->value);
    B_flatdict_delete_bucket(self, bucket);
    return result;
}

$WORD B_MappingD_flatdictD_setdefault(B_MappingD_flatdict wit, B_flatdict self,
                                     $WORD key, $WORD fallback) {
    uint64_t hash = B_hash(self->hashwit, key);
    B_flatdict_entry *entry;
    size_t bucket = B_flatdict_probe(self, hash, key, &entry);
    if (entry)
        return entry->value;
    B_flatdict_insert_at(self, bucket, hash, key, fallback);
    return fallback;
}

// Constant messages, so that a raise allocates no message. They are ASCII,
// so nchars is nbytes.
static const char flatdict_key_text[] = "getitem: key not in flatdict";
static const struct B_str flatdict_key_msg = {&B_strG_methods, sizeof flatdict_key_text - 1, sizeof flatdict_key_text - 1, (unsigned char *)flatdict_key_text};

static $WORD B_flatdict_getitem(B_flatdict self, $WORD key, B_Show show_key) {
    B_flatdict_entry *entry = B_flatdict_find(self, key);
    if (!entry)
        RAISE(B_KeyError, show_key, key, (B_str)&flatdict_key_msg);
    return entry->value;
}

$WORD B_IndexedD_MappingD_flatdictD___getitem__(B_IndexedD_MappingD_flatdict wit,
                                               B_flatdict self, $WORD key) {
    return B_flatdict_getitem(self, key, wit->W_ShowD_AD_IIndexed);
}

$WORD B_IIndexedD_MappingD_flatdictD___getitem__(B_IIndexedD_MappingD_flatdict wit,
                                                B_flatdict self, $WORD key) {
    return B_flatdict_getitem(self, key, wit->W_ShowD_AD_IIndexed);
}

B_NoneType B_IndexedD_MappingD_flatdictD___setitem__(B_IndexedD_MappingD_flatdict wit,
                                                    B_flatdict self, $WORD key, $WORD value) {
    return B_flatdict_setitem(self, key, value);
}

B_NoneType B_IndexedD_MappingD_flatdictD___delitem__(B_IndexedD_MappingD_flatdict wit,
                                                    B_flatdict self, $WORD key) {
    return B_flatdict_delitem(self, key);
}

bool B_flatdict_bool(B_flatdict self) {
    return self->numelements != 0;
}

B_DEFINE_BOOL(flatdict)

B_str B_ShowD_flatdictD___repr__(B_ShowD_flatdict wit, B_flatdict self) {
    B_list parts = B_listD_new(self->numelements);
    B_Show keys = wit->W_ShowD_AD_ShowD_flatdict;
    B_Show values = wit->W_ShowD_BD_ShowD_flatdict;
    B_flatdict_table *table = self->table;
    for (size_t i = 0; table && i < table->size; i++) {
        B_flatdict_entry *entry = &table->buckets[i];
        if (entry->value == FLATDICT_EMPTY)
            continue;
        B_str key = keys->$class->__repr__(keys, entry->key);
        B_str value = values->$class->__repr__(values, entry->value);
        B_list_base_append((B_list_base)parts, B_str_add(B_str_add(key, actStrFromCString(":")), value));
    }
    B_str body = B_strD_join_par('{', parts, '}');
    return B_str_add(B_str_add(actStrFromCString("flatdict("), body), actStrFromCString(")"));
}

B_str B_ShowD_flatdictD___str__(B_ShowD_flatdict wit, B_flatdict self) {
    return B_ShowD_flatdictD___repr__(wit, self);
}
