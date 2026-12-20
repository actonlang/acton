/*
 * Copyright (C) 2019-2021 Data Ductus AB
 *
 * Redistribution and use in source and binary forms, with or without modification, are permitted provided that the following conditions are met:
 *
 * 1. Redistributions of source code must retain the above copyright notice, this list of conditions and the following disclaimer.
 *
 * 2. Redistributions in binary form must reproduce the above copyright notice, this list of conditions and the following disclaimer
 *    in the documentation and/or other materials provided with the distribution.
 *
 * 3. Neither the name of the copyright holder nor the names of its contributors may be used to endorse or promote products derived
 *    from this software without specific prior written permission.
 *
 * THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDERS AND CONTRIBUTORS "AS IS" AND ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING,
 * BUT NOT LIMITED TO, THE IMPLIED WARRANTIES OF MERCHANTABILITY AND FITNESS FOR A PARTICULAR PURPOSE ARE DISCLAIMED. IN NO EVENT
 * SHALL THE COPYRIGHT HOLDER OR CONTRIBUTORS BE LIABLE FOR ANY DIRECT, INDIRECT, INCIDENTAL, SPECIAL, EXEMPLARY, OR CONSEQUENTIAL
 * DAMAGES (INCLUDING, BUT NOT LIMITED TO, PROCUREMENT OF SUBSTITUTE GOODS OR SERVICES; LOSS OF USE, DATA, OR PROFITS; OR BUSINESS
 * INTERRUPTION) HOWEVER CAUSED AND ON ANY THEORY OF LIABILITY, WHETHER IN CONTRACT, STRICT LIABILITY, OR TORT (INCLUDING NEGLIGENCE
 * OR OTHERWISE) ARISING IN ANY WAY OUT OF THE USE OF THIS SOFTWARE, EVEN IF ADVISED OF THE POSSIBILITY OF SUCH DAMAGE.
 */

#define PERTURB_SHIFT 5
#define MIN_SIZE UINT64_C(8)

static struct B_MemoryError B_set_table_too_large_error =
    STATIC_EXCEPTION(B_MemoryError, "set table is too large");
static struct B_ValueError B_set_empty_pop_error =
    STATIC_EXCEPTION(B_ValueError, "pop from an empty set");
static struct B_ValueError B_set_invalid_iterator_source_error =
    STATIC_EXCEPTION(B_ValueError, "set iterator source is not a set");
static struct B_ValueError B_set_invalid_serialized_error =
    STATIC_EXCEPTION(B_ValueError, "invalid serialized set");

// A table is an object of the class kind, of the class of its size. Its slot
// 0 holds no element: its hash is the class, where the collector finds it,
// and its key is dummy, the key of a deleted entry, so probes pass slot 0 as
// they pass a deleted entry, and fill does not count it. No insertion may
// take slot 0.
static $WORD _dummy;
#define dummy (&_dummy)
#define ACTIVE_ENTRY(e) ((e)->key != NULL && (e)->key != dummy)

// The classes of the tables of 2^i slots. The collector marks the keys of
// slots 1 to the mask of a small table by the bitmap descriptor of its class,
// and of a larger one by B_set_table_scan.
struct $TableG_class B_set_tableG_classes[64];

static struct GC_ms_entry *B_set_table_scan(GC_word *addr, struct GC_ms_entry *top,
                                            struct GC_ms_entry *lim, GC_word env) {
    B_setentry *table = (B_setentry *)addr;
    struct $TableG_class *cls = (struct $TableG_class *)table[0].hash;
    return acton_gc_scan_entries(addr, cls->$GCdescr, table + 1, env, cls->size - 1,
                                 &acton_gc_hash_key, top, lim);
}

static void B_set_register_tables(void) {
    $TableG_init_classes(B_set_tableG_classes, "set table", B_set_table_scan);
    for (uint64_t size = MIN_SIZE;; size *= 2) {
        GC_word descr = acton_gc_entries_descriptor(sizeof(B_setentry) / sizeof(GC_word),
                                                    size - 1, &acton_gc_hash_key);
        if (descr == 0)
            break;
        B_set_tableG_classes[__builtin_ctzll(size)].$GCdescr = descr;
    }
}

// An empty table of size slots, size a power of two of at least MIN_SIZE
static B_setentry *B_set_table_new(uint64_t size) {
    B_setentry *table = $TableG_new(size * sizeof(B_setentry),
                                    &B_set_tableG_classes[__builtin_ctzll(size)]);
    table[0].key = dummy;
    return table;
}

static uint64_t B_set_next_probe(uint64_t index, uint64_t *perturb, uint64_t mask) {
    *perturb >>= PERTURB_SHIFT;
    return (index * UINT64_C(5) + UINT64_C(1) + *perturb) & mask;
}

// The slot where a probe for hash starts, and its perturb. Slot 0 holds no
// element, so a probe that would start there starts at the next slot that
// B_set_next_probe gives, and visits the slots it would visit in a table that
// did not reserve slot 0, but that one. Passing slot 0 as a step would add a
// step to an eighth of the inserts into a small set.
static uint64_t B_set_first_probe(uint64_t hash, uint64_t *perturb, uint64_t mask) {
    uint64_t i = hash & mask;
    uint64_t later = hash >> PERTURB_SHIFT;
    *perturb = i == 0 ? later : hash;
    return i == 0 ? (later + UINT64_C(1)) & mask : i;
}

static void B_set_table_init_empty(B_set_table *set, B_Hashable hashwit) {
    ACTON_STORE(NULL, set->hashwit, hashwit);
    set->numelements = 0;
    set->fill = 0;
    set->mask = MIN_SIZE - 1;
    set->finger = 0;
    B_setentry *table = B_set_table_new(MIN_SIZE);
    // set may be the table of an existing set (clear). Its object is not
    // known here, only the struct inside it.
    set->table = table;
    ACTON_WBAR(NULL, &set->table, table);
}

static void B_set_insert_clean(B_setentry *table, uint64_t mask, $WORD key, uint64_t hash) {
    uint64_t perturb;
    uint64_t i = B_set_first_probe(hash, &perturb, mask);
    while (true) {
        B_setentry *entry = &table[i];
        if (entry->key == NULL) {
            entry->key = key;
            entry->hash = hash;
            return;
        }
        i = B_set_next_probe(i, &perturb, mask);
    }
}

// Allocate an empty table with more than minsize entries and set *mask.
static B_setentry *B_set_table_alloc(uint64_t minsize, uint64_t *mask) {
    uint64_t size = MIN_SIZE;

    while (size <= minsize) {
        if (size > UINT64_MAX / UINT64_C(2))
            RAISE_EXC(&B_set_table_too_large_error);
        size <<= 1;
    }
    if (size > SIZE_MAX / sizeof(B_setentry))
        RAISE_EXC(&B_set_table_too_large_error);

    B_setentry *table = B_set_table_new(size);
    *mask = size - 1;
    return table;
}

static void B_set_table_resize(B_set_table *set, uint64_t minsize) {
    uint64_t oldmask = set->mask;
    B_setentry *newtable = B_set_table_alloc(minsize, &set->mask);
    // Read after the allocation, as in B_dict_rebuild
    B_setentry *oldtable = set->table;
    // newtable is filled below while a local holds it
    set->table = newtable;
    ACTON_WBAR(NULL, &set->table, newtable);

    // From slot 1: slot 0 holds no element
    if (set->fill == set->numelements) {
        for (B_setentry *entry = oldtable + 1; entry <= oldtable + oldmask; entry++) {
            if (entry->key != NULL)
                B_set_insert_clean(newtable, set->mask, entry->key, entry->hash);
        }
    } else {
        set->fill = set->numelements;
        for (B_setentry *entry = oldtable + 1; entry <= oldtable + oldmask; entry++) {
            if (ACTIVE_ENTRY(entry))
                B_set_insert_clean(newtable, set->mask, entry->key, entry->hash);
        }
    }
}

static B_setentry *B_set_table_lookkey(B_set_table *set, $WORD key, uint64_t hash) {
    B_Hashable hashwit = set->hashwit;
    uint64_t mask = set->mask;
    uint64_t perturb;
    uint64_t i = B_set_first_probe(hash, &perturb, mask);
    B_setentry *entry = &set->table[i];

    if (entry->key == NULL)
        return entry;

    while (true) {
        $WORD startkey = entry->key;
        if (startkey != dummy && entry->hash == hash) {
            if (startkey == key || hashwit->$class->__eq__(hashwit, startkey, key))
                return entry;
        }
        i = B_set_next_probe(i, &perturb, mask);
        entry = &set->table[i];
        if (entry->key == NULL)
            return entry;
    }
}

static bool B_set_table_contains_hash(B_set_table *set, $WORD elem, uint64_t hash) {
    B_setentry *entry = B_set_table_lookkey(set, elem, hash);
    return ACTIVE_ENTRY(entry);
}

bool B_set_table_contains(B_set_table *set, $WORD elem) {
    return B_set_table_contains_hash(set, elem, B_hash(set->hashwit, elem));
}

static void B_set_table_add_hash(B_set_table *set, $WORD key, uint64_t hash) {
    B_Hashable hashwit = set->hashwit;
    B_setentry *freeslot = NULL;
    uint64_t mask = set->mask;
    uint64_t perturb;
    uint64_t i = B_set_first_probe(hash, &perturb, mask);
    B_setentry *entry = &set->table[i];

    if (entry->key == NULL)
        goto found_unused;

    while (true) {
        $WORD startkey = entry->key;
        if (startkey == dummy) {
            if (freeslot == NULL && entry != set->table)
                freeslot = entry;
        } else if (entry->hash == hash) {
            if (startkey == key || hashwit->$class->__eq__(hashwit, startkey, key))
                return;
        }

        i = B_set_next_probe(i, &perturb, mask);
        entry = &set->table[i];
        if (entry->key == NULL)
            goto found_unused_or_dummy;
    }

found_unused_or_dummy:
    if (freeslot != NULL) {
        set->numelements++;
        freeslot->key = key;
        ACTON_WBAR(set->table, &freeslot->key, key);
        freeslot->hash = hash;
        return;
    }

found_unused:
    set->fill++;
    set->numelements++;
    entry->key = key;
    ACTON_WBAR(set->table, &entry->key, key);
    entry->hash = hash;
    if (set->fill * UINT64_C(5) < mask * UINT64_C(3))
        return;

    uint64_t growth = set->numelements > UINT64_C(50000) ? UINT64_C(2) : UINT64_C(4);
    if (set->numelements > UINT64_MAX / growth)
        RAISE_EXC(&B_set_table_too_large_error);
    B_set_table_resize(set, set->numelements * growth);
}

B_NoneType B_set_table_add(B_set_table *set, $WORD key) {
    B_set_table_add_hash(set, key, B_hash(set->hashwit, key));
    return B_None;
}

static void B_set_table_drop_entry(B_set_table *set, B_setentry *entry) {
    entry->key = dummy;
    entry->hash = 0;
    set->numelements--;
}

static bool B_set_table_discard_hash(B_set_table *set, $WORD elem, uint64_t hash) {
    B_setentry *entry = B_set_table_lookkey(set, elem, hash);
    if (ACTIVE_ENTRY(entry)) {
        B_set_table_drop_entry(set, entry);
        return true;
    }
    return false;
}

static void B_set_table_clear(B_set_table *set) {
    B_set_table_init_empty(set, set->hashwit);
}

// Copy src into dst. If at most 1/8 of the table of src holds elements, size
// the new table for the elements and not for the capacity of src.
static void B_set_table_copy_into(B_set_table *dst, B_set_table *src) {
    // The new table is filled while a local holds it
    if (src->numelements * UINT64_C(8) > src->mask) {
        // Slot 0 of the new table is set already
        B_setentry *table = B_set_table_new(src->mask + 1);
        memcpy(table + 1, src->table + 1, src->mask * sizeof(B_setentry));
        // The struct copy also installs the retained Hashable witness.
        ACTON_WBAR_RANGE(NULL, dst, sizeof(B_set_table));
        memcpy(dst, src, sizeof(B_set_table));
        dst->table = table;
        ACTON_WBAR(NULL, &dst->table, table);
        return;
    }
    ACTON_STORE(NULL, dst->hashwit, src->hashwit);
    B_setentry *table = B_set_table_alloc(src->numelements * UINT64_C(2), &dst->mask);
    dst->numelements = src->numelements;
    dst->fill = src->numelements;
    dst->finger = 0;
    for (uint64_t i = 0; i <= src->mask; i++) {
        B_setentry *entry = &src->table[i];
        if (ACTIVE_ENTRY(entry))
            B_set_insert_clean(table, dst->mask, entry->key, entry->hash);
    }
    dst->table = table;
    ACTON_WBAR(NULL, &dst->table, table);
}

static B_NoneType B_set_table_init_from_iterable(B_set_table *set, B_Hashable hashwit, B_Iterable wit, $WORD iterable) {
    B_set_table_init_empty(set, hashwit);
    if (wit && iterable) {
        B_Iterator it = wit->$class->__iter__(wit, iterable);
        $WORD nxt;
        while (it->$class->__next__(it, &nxt)) {
            B_set_table_add(set, nxt);
        }
    }
    return B_None;
}

B_str B_set_table_str(B_set_table *set, B_Show show) {
    B_list parts = B_listD_new(set->numelements);
    B_SequenceD_list wit = B_SequenceD_listG_witness;
    for (uint64_t i = 0; i <= set->mask; i++) {
        B_setentry *entry = &set->table[i];
        if (ACTIVE_ENTRY(entry)) {
            B_value elem = (B_value)entry->key;
            B_str part = show->$class->__repr__(show, elem);
            wit->$class->append(wit, parts, part);
        }
    }
    return B_strD_join_par('{', parts, '}');
}

static void B_set_table_serialize_payload(B_set_table *set, int class_id, $Serial$state state) {
    $ROW row = $add_header(class_id, 4, state);
    row->blob[0] = ($WORD)set->numelements;
    row->blob[1] = ($WORD)set->fill;
    row->blob[2] = ($WORD)set->mask;
    row->blob[3] = ($WORD)set->finger;

    // Restore the policy as part of the object graph, even for an empty set.
    $step_serialize(set->hashwit, state);
    for (uint64_t i = 0; i <= set->mask; i++) {
        B_setentry *entry = &set->table[i];
        if (entry->key == dummy) {
            $step_serialize(toB_u64(UINT64_MAX), state);
            $step_serialize(NULL, state);
        } else {
            $step_serialize(toB_u64(entry->hash), state);
            $step_serialize(entry->key, state);
        }
    }
}

static void B_set_table_deserialize_payload(B_set_table *set, $ROW row, $Serial$state state) {
    ACTON_STORE(NULL, set->hashwit, (B_Hashable)$step_deserialize(state));
    set->numelements = (uint64_t)(uintptr_t)row->blob[0];
    set->fill = (uint64_t)(uintptr_t)row->blob[1];
    set->mask = (uint64_t)(uintptr_t)row->blob[2];
    set->finger = (uint64_t)(uintptr_t)row->blob[3];
    // The class of the table, which the collector marks it by, is the class
    // of a table of a power of two of slots, at least MIN_SIZE
    if (set->mask < MIN_SIZE - 1 || (set->mask & (set->mask + 1)) != 0 ||
        set->mask >= SIZE_MAX / sizeof(B_setentry))
        RAISE_EXC(&B_set_invalid_serialized_error);
    // The table is filled while only a local holds it, then stored into the
    // set, which the --db restore may have allocated in an earlier pass
    B_setentry *table = B_set_table_new(set->mask + 1);
    $WORD first = NULL;
    uint64_t first_hash = 0;
    for (uint64_t i = 0; i <= set->mask; i++) {
        uint64_t hash = fromB_u64((B_u64)$step_deserialize(state));
        $WORD key = $step_deserialize(state);
        // A deleted entry
        if (key == NULL && hash == UINT64_MAX) {
            key = dummy;
            hash = 0;
        }
        if (i == 0) {
            // Slot 0 holds no element. An element in slot 0 of the row, of a
            // table that did not reserve it, goes in after the others.
            if (key != NULL && key != dummy) {
                first = key;
                first_hash = hash;
            }
            continue;
        }
        table[i].key = key;
        table[i].hash = hash;
    }
    if (first != NULL)
        B_set_insert_clean(table, set->mask, first, first_hash);
    set->table = table;
    ACTON_WBAR(NULL, &set->table, table);
}

bool B_set_table_isdisjoint(B_set_table *set, B_set_table *other) {
    if (set == other)
        return set->numelements == 0;
    if (other->mask > set->mask)
        return B_set_table_isdisjoint(other, set);
    for (uint64_t i = 0; i <= other->mask; i++) {
        B_setentry *entry = &other->table[i];
        if (ACTIVE_ENTRY(entry) && B_set_table_contains_hash(set, entry->key, entry->hash))
            return false;
    }
    return true;
}

bool B_set_table_eq(B_set_table *set, B_set_table *other) {
    if (set == other)
        return true;
    if (set->numelements != other->numelements)
        return false;
    if (other->mask > set->mask)
        return B_set_table_eq(other, set);
    for (uint64_t i = 0; i <= other->mask; i++) {
        B_setentry *entry = &other->table[i];
        if (ACTIVE_ENTRY(entry) && !B_set_table_contains_hash(set, entry->key, entry->hash))
            return false;
    }
    return true;
}

bool B_set_table_gt(B_set_table *set, B_set_table *other) {
    if (set == other || set->numelements <= other->numelements)
        return false;
    for (uint64_t i = 0; i <= other->mask; i++) {
        B_setentry *entry = &other->table[i];
        if (ACTIVE_ENTRY(entry) && !B_set_table_contains_hash(set, entry->key, entry->hash))
            return false;
    }
    return true;
}

bool B_set_table_ge(B_set_table *set, B_set_table *other) {
    if (set == other)
        return true;
    if (set->numelements < other->numelements)
        return false;
    for (uint64_t i = 0; i <= other->mask; i++) {
        B_setentry *entry = &other->table[i];
        if (ACTIVE_ENTRY(entry) && !B_set_table_contains_hash(set, entry->key, entry->hash))
            return false;
    }
    return true;
}

// In-place operations change set and do not copy it. Each walks the table of
// other, or the smaller table when the result allows either.

void B_set_table_ior(B_set_table *set, B_set_table *other) {
    if (set == other)
        return;
    for (uint64_t i = 0; i <= other->mask; i++) {
        B_setentry *entry = &other->table[i];
        if (ACTIVE_ENTRY(entry))
            B_set_table_add_hash(set, entry->key, entry->hash);
    }
}

void B_set_table_isub(B_set_table *set, B_set_table *other) {
    if (set == other) {
        B_set_table_clear(set);
        return;
    }
    if (set->numelements == 0 || other->numelements == 0)
        return;
    if (other->mask <= set->mask) {
        for (uint64_t i = 0; i <= other->mask; i++) {
            B_setentry *entry = &other->table[i];
            if (ACTIVE_ENTRY(entry))
                B_set_table_discard_hash(set, entry->key, entry->hash);
        }
    } else {
        for (uint64_t i = 0; i <= set->mask; i++) {
            B_setentry *entry = &set->table[i];
            if (ACTIVE_ENTRY(entry) && B_set_table_contains_hash(other, entry->key, entry->hash))
                B_set_table_drop_entry(set, entry);
        }
    }
}

void B_set_table_iand(B_set_table *set, B_set_table *other) {
    if (set == other)
        return;
    if (set->mask <= other->mask) {
        for (uint64_t i = 0; i <= set->mask; i++) {
            B_setentry *entry = &set->table[i];
            if (ACTIVE_ENTRY(entry) && !B_set_table_contains_hash(other, entry->key, entry->hash))
                B_set_table_drop_entry(set, entry);
        }
        return;
    }
    // The table of other is smaller: build the result in a new table that
    // keeps the elements of set, and replace the table of set.
    B_set_table res;
    B_set_table_init_empty(&res, set->hashwit);
    for (uint64_t i = 0; i <= other->mask; i++) {
        B_setentry *entry = &other->table[i];
        if (!ACTIVE_ENTRY(entry))
            continue;
        B_setentry *found = B_set_table_lookkey(set, entry->key, entry->hash);
        if (ACTIVE_ENTRY(found))
            B_set_table_add_hash(&res, found->key, found->hash);
    }
    *set = res;
    ACTON_WBAR(NULL, &set->table, res.table);
}

void B_set_table_ixor(B_set_table *set, B_set_table *other) {
    if (set == other) {
        B_set_table_clear(set);
        return;
    }
    for (uint64_t i = 0; i <= other->mask; i++) {
        B_setentry *entry = &other->table[i];
        if (ACTIVE_ENTRY(entry) && !B_set_table_discard_hash(set, entry->key, entry->hash))
            B_set_table_add_hash(set, entry->key, entry->hash);
    }
}

// Binary operations build the result in res.

static void B_set_table_sub_into(B_set_table *res, B_set_table *set, B_set_table *other) {
    B_set_table_copy_into(res, set);
    B_set_table_isub(res, other);
}

static void B_set_table_and_into(B_set_table *res, B_set_table *set, B_set_table *other) {
    if (other->mask < set->mask) {
        B_set_table_and_into(res, other, set);
        return;
    }
    B_set_table_init_empty(res, set->hashwit);
    for (uint64_t i = 0; i <= set->mask; i++) {
        B_setentry *entry = &set->table[i];
        if (ACTIVE_ENTRY(entry) && B_set_table_contains_hash(other, entry->key, entry->hash))
            B_set_table_add_hash(res, entry->key, entry->hash);
    }
}

static void B_set_table_or_into(B_set_table *res, B_set_table *set, B_set_table *other) {
    if (other->numelements > set->numelements) {
        B_set_table_or_into(res, other, set);
        return;
    }
    B_set_table_copy_into(res, set);
    B_set_table_ior(res, other);
}

static void B_set_table_xor_into(B_set_table *res, B_set_table *set, B_set_table *other) {
    if (other->numelements > set->numelements) {
        B_set_table_xor_into(res, other, set);
        return;
    }
    B_set_table_copy_into(res, set);
    B_set_table_ixor(res, other);
}

$WORD B_set_table_pop(B_set_table *set) {
    if (set->numelements == 0)
        RAISE_EXC(&B_set_empty_pop_error);

    B_setentry *entry = set->table + (set->finger & set->mask);
    B_setentry *limit = set->table + set->mask;

    while (entry->key == NULL || entry->key == dummy) {
        entry++;
        if (entry > limit)
            entry = set->table;
    }
    $WORD res = entry->key;
    entry->key = dummy;
    entry->hash = 0;
    set->numelements--;
    set->finger = (uint64_t)(entry - set->table) + UINT64_C(1);
    return res;
}

// Allocate a set or an iset object. The caller fills its data.
static B_set B_set_alloc(void) {
    B_set res = acton_new(sizeof(struct B_set), &B_setG_methods, GC_I_NORMAL);
    return res;
}



B_NoneType B_set_hash_table(B_set_table *set, B_hasher h) {
    uint64_t sum = UINT64_C(0x1927868237a12d3b);
    uint64_t xors = UINT64_C(0x9e3779b97f4a7c15) ^ set->numelements;
    for (uint64_t i = 0; i <= set->mask; i++) {
        B_setentry *entry = &set->table[i];
        if (ACTIVE_ENTRY(entry)) {
            // Set entries retain the independent, seed-zero element hash used
            // for lookup.  Reuse it instead of hashing every element again.
            uint64_t d = entry->hash;
            sum += d;
            xors ^= d + UINT64_C(0x9e3779b97f4a7c15);
        }
    }
    uint64_t parts[3] = { set->numelements, sum, xors };
    zig_hash_wyhash_update(h->_hasher, (const uint8_t *)parts, sizeof(parts));
    return B_None;
}


// Shared constructors for set/iset algebra; the caller selects the result class.
B_set_base B_set_base_union(B_set_table *set, B_set_table *other, $SuperG_class cls) {
    B_set_base res = acton_new(sizeof(struct B_set_base), cls, GC_I_NORMAL);
    B_set_table_or_into(&res->data, set, other);
    return res;
}
B_set_base B_set_base_intersection(B_set_table *set, B_set_table *other, $SuperG_class cls) {
    B_set_base res = acton_new(sizeof(struct B_set_base), cls, GC_I_NORMAL);
    B_set_table_and_into(&res->data, set, other);
    return res;
}
B_set_base B_set_base_difference(B_set_table *set, B_set_table *other, $SuperG_class cls) {
    B_set_base res = acton_new(sizeof(struct B_set_base), cls, GC_I_NORMAL);
    B_set_table_sub_into(&res->data, set, other);
    return res;
}
B_set_base B_set_base_symmetric_difference(B_set_table *set, B_set_table *other, $SuperG_class cls) {
    B_set_base res = acton_new(sizeof(struct B_set_base), cls, GC_I_NORMAL);
    B_set_table_xor_into(&res->data, set, other);
    return res;
}

// set object methods ///////////////////////////////////////////////////////////////////////////////

B_set B_setG_new(B_Hashable hashwit, B_Iterable wit, $WORD iterable) {
    return $NEW(B_set, hashwit, wit, iterable);
}

B_NoneType B_setD___init__(B_set set, B_Hashable hashwit, B_Iterable wit, $WORD iterable) {
    return B_set_table_init_from_iterable(&set->data, hashwit, wit, iterable);
}

bool B_set_bool(B_set self) {
    return self->data.numelements > 0;
}

void B_setD___serialize__(B_set self, $Serial$state state) {
    B_int prevkey = (B_int)B_dictD_get(state->done, self, NULL);
    if (prevkey) {
        int64_t pk = fromB_int(prevkey);
        $val_serialize(-SET_ID, &pk, state);
        return;
    }
    B_dictD_setitem(state->done, self, toB_int(state->row_no));
    B_set_table_serialize_payload(&self->data, SET_ID, state);
}

B_set B_setD___deserialize__(B_set res, $Serial$state state) {
    $ROW row = state->row;
    state->row = row->next;
    state->row_no++;
    if (row->class_id < 0)
        return B_dictD_get(state->done, toB_int((int64_t)(intptr_t)row->blob[0]), NULL);

    if (!res)
        res = acton_new(sizeof(struct B_set), &B_setG_methods, GC_I_NORMAL);
    else
        res->$class = &B_setG_methods;
    B_dictD_setitem(state->done, toB_int(state->row_no - 1), res);
    B_set_table_deserialize_payload(&res->data, row, state);
    return res;
}

void B_set_add_entry(B_set set, $WORD key, uint64_t hash) {
    B_set_table_add_hash(&set->data, key, hash);
}

B_set B_set_copy(B_set set) {
    B_set res = B_set_alloc();
    B_set_table_copy_into(&res->data, &set->data);
    return res;
}

// iset object methods /////////////////////////////////////////////////////////////////////////////

B_iset B_isetG_new(B_Hashable hashwit, B_Iterable wit, $WORD iterable) {
    return $NEW(B_iset, hashwit, wit, iterable);
}

B_NoneType B_isetD___init__(B_iset set, B_Hashable hashwit, B_Iterable wit, $WORD iterable) {
    return B_set_table_init_from_iterable(&set->data, hashwit, wit, iterable);
}

bool B_iset_bool(B_iset self) {
    return self->data.numelements > 0;
}

void B_isetD___serialize__(B_iset self, $Serial$state state) {
    B_set_table_serialize_payload(&self->data, ISET_ID, state);
}

B_iset B_isetD___deserialize__(B_iset res, $Serial$state state) {
    if (!res)
        res = $DNEW(B_iset, state);
    else
        res->$class = &B_isetG_methods;
    $ROW row = state->row;
    state->row = row->next;
    state->row_no++;
    B_set_table_deserialize_payload(&res->data, row, state);
    return res;
}

// Iterators ////////////////////////////////////////////////////////////////////////////////////////

static B_set_table *B_set_table_from_iter_src($WORD src) {
    if (src == NULL)
        return NULL;
    $SuperG_class cls = (($Super)src)->$class;
    if (cls == ($SuperG_class)&B_setG_methods)
        return &((B_set)src)->data;
    if (cls == ($SuperG_class)&B_isetG_methods)
        return &((B_iset)src)->data;
    RAISE_EXC(&B_set_invalid_iterator_source_error);
    return NULL;
}

static B_setentry *B_IteratorD_set_next_entry_maybe(B_IteratorD_set self) {
    B_set_table *set = self->data;
    uint64_t i = self->nxt;
    while (i <= set->mask) {
        B_setentry *entry = &set->table[i];
        if (ACTIVE_ENTRY(entry)) {
            self->nxt = i + 1;
            return entry;
        }
        i++;
    }
    return NULL;
}
static B_Iterator B_set_iter_table_init(B_IteratorD_set iter, $WORD src, B_set_table *set) {
    iter->$class = &B_IteratorD_setG_methods;
    iter->src = src;
    iter->data = set;
    iter->nxt = 0;
    return (B_Iterator)iter;
}

B_Iterator $setD_U_iter_init(B_IteratorD_set iter, B_set src) {
    return B_set_iter_table_init(iter, src, &src->data);
}

B_Iterator $isetD_U_iter_init(B_IteratorD_set iter, B_iset src) {
    return B_set_iter_table_init(iter, src, &src->data);
}

B_Iterator B_set_base_iter(B_set_base set) {
    B_IteratorD_set iter = acton_new(sizeof(struct B_IteratorD_set), &B_IteratorD_setG_methods, GC_I_NORMAL);
    return B_set_iter_table_init(iter, set, &set->data);
}
static bool B_IteratorD_set_next(B_IteratorD_set self, $WORD *out) {
    B_setentry *entry = B_IteratorD_set_next_entry_maybe(self);
    if (!entry)
        return false;
    *out = entry->key;
    return true;
}

B_IteratorD_set B_IteratorD_setG_new(B_set s) {
    return $NEW(B_IteratorD_set, s);
}

void B_IteratorD_set_init(B_IteratorD_set self, B_set set) {
    self->src = set;
    self->data = &set->data;
    self->nxt = 0;
}

bool B_IteratorD_set_bool(B_IteratorD_set self) {
    return true;
}

B_str B_IteratorD_set_str(B_IteratorD_set self) {
    return $FORMAT("<set keys iterator object at %p>", self);
}

void B_IteratorD_set_serialize(B_IteratorD_set self, $Serial$state state) {
    $step_serialize(self->src, state);
    $step_serialize(toB_u64(self->nxt), state);
}

B_IteratorD_set B_IteratorD_setD__deserialize(B_IteratorD_set res, $Serial$state state) {
    if (!res)
        res = $DNEW(B_IteratorD_set, state);
    ACTON_STORE(res, res->src, $step_deserialize(state));
    ACTON_STORE(res, res->data, B_set_table_from_iter_src(res->src));
    res->nxt = fromB_u64((B_u64)$step_deserialize(state));
    return res;
}

struct B_IteratorD_setG_class B_IteratorD_setG_methods = {"B_IteratorD_set", 0, UNASSIGNED, ($SuperG_class)&B_IteratorG_methods,
                                                          B_IteratorD_set_init, B_IteratorD_set_serialize,
                                                          B_IteratorD_setD__deserialize, B_IteratorD_set_next
};

// Set[set] wrappers ////////////////////////////////////////////////////////////////////////////////

B_Iterator B_SetD_setD___iter__(B_SetD_set wit, B_set set) {
    return B_set_base_iter((B_set_base)set);
}

B_set B_SetD_setD___fromiter__(B_SetD_set wit, B_Iterable wit2, $WORD iter) {
    return B_setG_new(wit->W_HashableD_AD_SetD_set, wit2, iter);
}

int64_t B_SetD_setD___len__(B_SetD_set wit, B_set set) {
    return (int64_t)set->data.numelements;
}

bool B_SetD_setD___contains__(B_SetD_set wit, B_set set, $WORD val) {
    return B_set_table_contains(&set->data, val);
}

bool B_SetD_setD___containsnot__(B_SetD_set wit, B_set set, $WORD val) {
    return !B_SetD_setD___contains__(wit, set, val);
}

bool B_SetD_setD_isdisjoint(B_SetD_set wit, B_set set, B_set other) {
    return B_set_table_isdisjoint(&set->data, &other->data);
}

B_NoneType B_SetD_setD_add(B_SetD_set wit, B_set set, $WORD elem) {
    B_set_table_add(&set->data, elem);
    return B_None;
}

B_NoneType B_set_base_update(B_set_base set, B_Iterable otherwit, $WORD other) {
    if (set == other)
        return B_None;
    B_Iterator it = otherwit->$class->__iter__(otherwit, other);
    $WORD next;
    while (it->$class->__next__(it, &next)) {
        B_set_table_add(&set->data, next);
    }
    return B_None;
}

B_NoneType B_SetD_setD_update(B_SetD_set wit, B_set set, B_Iterable otherwit, $WORD other) {
    return B_set_base_update((B_set_base)set, otherwit, other);
}

B_NoneType B_set_table_discard(B_set_table *set, $WORD elem) {
    B_set_table_discard_hash(set, elem, B_hash(set->hashwit, elem));
    return B_None;
}

B_NoneType B_SetD_setD_discard(B_SetD_set wit, B_set set, $WORD elem) {
    return B_set_table_discard(&set->data, elem);
}

$WORD B_SetD_setD_pop(B_SetD_set wit, B_set set) {
    return B_set_table_pop(&set->data);
}

bool B_OrdD_SetD_setD___eq__(B_OrdD_SetD_set wit, B_set set, B_set other) {
    return B_set_table_eq(&set->data, &other->data);
}

bool B_OrdD_SetD_setD___ne__(B_OrdD_SetD_set wit, B_set set, B_set other) {
    return !B_OrdD_SetD_setD___eq__(wit, set, other);
}

bool B_OrdD_SetD_setD___gt__(B_OrdD_SetD_set wit, B_set set, B_set other) {
    return B_set_table_gt(&set->data, &other->data);
}

bool B_OrdD_SetD_setD___ge__(B_OrdD_SetD_set wit, B_set set, B_set other) {
    return B_set_table_ge(&set->data, &other->data);
}

bool B_OrdD_SetD_setD___lt__(B_OrdD_SetD_set wit, B_set set, B_set other) {
    return B_OrdD_SetD_setD___gt__(wit, other, set);
}

bool B_OrdD_SetD_setD___le__(B_OrdD_SetD_set wit, B_set set, B_set other) {
    return B_OrdD_SetD_setD___ge__(wit, other, set);
}

B_set B_MinusD_SetD_setD___sub__(B_MinusD_SetD_set wit, B_set set, B_set other) {
    return (B_set)B_set_base_difference(&set->data, &other->data, ($SuperG_class)&B_setG_methods);
}

B_set B_LogicalD_SetD_setD___and__(B_LogicalD_SetD_set wit, B_set set, B_set other) {
    return (B_set)B_set_base_intersection(&set->data, &other->data, ($SuperG_class)&B_setG_methods);
}

B_set B_LogicalD_SetD_setD___or__(B_LogicalD_SetD_set wit, B_set set, B_set other) {
    return (B_set)B_set_base_union(&set->data, &other->data, ($SuperG_class)&B_setG_methods);
}

B_set B_LogicalD_SetD_setD___xor__(B_LogicalD_SetD_set wit, B_set set, B_set other) {
    return (B_set)B_set_base_symmetric_difference(&set->data, &other->data, ($SuperG_class)&B_setG_methods);
}

B_set B_MinusD_SetD_setD___isub__(B_MinusD_SetD_set wit, B_set set, B_set other) {
    return (B_set)B_set_base_isub((B_set_base)set, (B_set_base)other);
}

B_set B_LogicalD_SetD_setD___iand__(B_LogicalD_SetD_set wit, B_set set, B_set other) {
    return (B_set)B_set_base_iand((B_set_base)set, (B_set_base)other);
}

B_set B_LogicalD_SetD_setD___ior__(B_LogicalD_SetD_set wit, B_set set, B_set other) {
    return (B_set)B_set_base_ior((B_set_base)set, (B_set_base)other);
}

B_set B_LogicalD_SetD_setD___ixor__(B_LogicalD_SetD_set wit, B_set set, B_set other) {
    return (B_set)B_set_base_ixor((B_set_base)set, (B_set_base)other);
}

// Freeze[set] /////////////////////////////////////////////////////////////////////////////////////

B_iset B_FreezeD_setD_freeze(B_FreezeD_set wit, B_set self) {
    B_iset frozen = (B_iset)self;
    frozen->$class = &B_isetG_methods;
    return frozen;
}

// ISet[iset] wrappers //////////////////////////////////////////////////////////////////////////////

B_Iterator B_ISetD_isetD___iter__(B_ISetD_iset wit, B_iset set) {
    return B_set_base_iter((B_set_base)set);
}

B_iset B_ISetD_isetD___fromiter__(B_ISetD_iset wit, B_Iterable wit2, $WORD iter) {
    return B_isetG_new(wit->W_HashableD_AD_ISetD_iset, wit2, iter);
}

int64_t B_ISetD_isetD___len__(B_ISetD_iset wit, B_iset set) {
    return (int64_t)set->data.numelements;
}

bool B_ISetD_isetD___contains__(B_ISetD_iset wit, B_iset set, $WORD val) {
    return B_set_table_contains(&set->data, val);
}

bool B_ISetD_isetD___containsnot__(B_ISetD_iset wit, B_iset set, $WORD val) {
    return !B_ISetD_isetD___contains__(wit, set, val);
}

bool B_ISetD_isetD_isdisjoint(B_ISetD_iset wit, B_iset set, B_iset other) {
    return B_set_table_isdisjoint(&set->data, &other->data);
}

bool B_OrdD_ISetD_isetD___eq__(B_OrdD_ISetD_iset wit, B_iset set, B_iset other) {
    return B_set_table_eq(&set->data, &other->data);
}

bool B_OrdD_ISetD_isetD___ne__(B_OrdD_ISetD_iset wit, B_iset set, B_iset other) {
    return !B_OrdD_ISetD_isetD___eq__(wit, set, other);
}

bool B_OrdD_ISetD_isetD___gt__(B_OrdD_ISetD_iset wit, B_iset set, B_iset other) {
    return B_set_table_gt(&set->data, &other->data);
}

bool B_OrdD_ISetD_isetD___ge__(B_OrdD_ISetD_iset wit, B_iset set, B_iset other) {
    return B_set_table_ge(&set->data, &other->data);
}

bool B_OrdD_ISetD_isetD___lt__(B_OrdD_ISetD_iset wit, B_iset set, B_iset other) {
    return B_OrdD_ISetD_isetD___gt__(wit, other, set);
}

bool B_OrdD_ISetD_isetD___le__(B_OrdD_ISetD_iset wit, B_iset set, B_iset other) {
    return B_OrdD_ISetD_isetD___ge__(wit, other, set);
}

B_iset B_MinusD_ISetD_isetD___sub__(B_MinusD_ISetD_iset wit, B_iset set, B_iset other) {
    return (B_iset)B_set_base_difference(&set->data, &other->data, ($SuperG_class)&B_isetG_methods);
}

B_iset B_LogicalD_ISetD_isetD___and__(B_LogicalD_ISetD_iset wit, B_iset set, B_iset other) {
    return (B_iset)B_set_base_intersection(&set->data, &other->data, ($SuperG_class)&B_isetG_methods);
}

B_iset B_LogicalD_ISetD_isetD___or__(B_LogicalD_ISetD_iset wit, B_iset set, B_iset other) {
    return (B_iset)B_set_base_union(&set->data, &other->data, ($SuperG_class)&B_isetG_methods);
}

B_iset B_LogicalD_ISetD_isetD___xor__(B_LogicalD_ISetD_iset wit, B_iset set, B_iset other) {
    return (B_iset)B_set_base_symmetric_difference(&set->data, &other->data, ($SuperG_class)&B_isetG_methods);
}

B_NoneType B_HashableD_isetD_hash(B_HashableD_iset wit, B_iset set, B_hasher h) {
    B_set_hash_table(&set->data, h);
    return B_None;
}

#undef ACTIVE_ENTRY
#undef dummy

B_DEFINE_BOOL(set)
B_DEFINE_BOOL(iset)



B_str B_ShowD_setD___str__(B_ShowD_set witness, B_set self) {
    return B_set_table_str(&self->data, witness->W_ShowD_AD_ShowD_set);
}

B_str B_ShowD_setD___repr__(B_ShowD_set witness, B_set self) {
    return B_set_table_str(&self->data, witness->W_ShowD_AD_ShowD_set);
}

B_str B_iset_str(B_iset self, B_Show elements) {
    B_str contents = B_set_table_str(&self->data, elements);
    return $FORMAT_len("iset(%s)", 8, contents);
}


B_str B_ShowD_isetD___str__(B_ShowD_iset witness, B_iset self) {
    return B_iset_str(self, witness->W_ShowD_AD_ShowD_iset);
}

B_str B_ShowD_isetD___repr__(B_ShowD_iset witness, B_iset self) {
    return B_iset_str(self, witness->W_ShowD_AD_ShowD_iset);
}
