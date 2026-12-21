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
#include <limits.h>

static struct B_MemoryError B_dict_allocation_failed_error =
    STATIC_EXCEPTION(B_MemoryError, "memory allocation failed");
static struct B_ValueError B_dict_invalid_iterator_source_error =
    STATIC_EXCEPTION(B_ValueError, "dict iterator source is not a dict");

static struct B_ValueError B_dict_invalid_reservation_error =
    STATIC_EXCEPTION(B_ValueError, "dict.reserve requires a nonnegative entry count");
static struct B_ValueError B_dict_invalid_serialized_table_error =
    STATIC_EXCEPTION(B_ValueError, "invalid serialized dict");

// types //////////////////////////////////////////////////////////////////////////////////////

typedef struct $entry_struct {
    uint64_t hash;
    $WORD key;
    $WORD value;  // deleted entry has value DELETED
} *$entry_t;

// A table is an object of the class kind, of the class of its size in
// B_dict_tableG_classes
struct $table_struct {
    struct $TableG_class *$class;
    int64_t tb_size;     // size of dk_indices array; must be power of 2
    int64_t tb_usable;   // nr of unused entries in tb_entries (deleted entries are counted as used)
    int64_t tb_nentries; // nr of used entries in tb_entries
    int  tb_indices[];   // array of indices
    // after this follows tb_entries array;
};

// A deleted entry holds DELETED as its value and NULL as its key
#define DELETED (($WORD)1)
#define INIT_SIZE 4
#define DKIX_EMPTY (-1)
#define DKIX_DUMMY (-2)  /* Used internally */
#define TB_ENTRIES(tb)                                          \
    (($entry_t)(&((int*)((tb)->tb_indices))[(tb)->tb_size]))

#define PERTURB_SHIFT 5

// The classes of the tables of 2^i buckets. The collector marks the keys and
// values of every entry of a small table, by the bitmap descriptor of its
// class, and of the entries that a larger table counts in tb_nentries, by
// B_dict_table_scan. The entries after those hold no pointer.
struct $TableG_class B_dict_tableG_classes[64];

static struct GC_ms_entry *B_dict_table_scan(GC_word *addr, struct GC_ms_entry *top,
                                             struct GC_ms_entry *lim, GC_word env) {
    $table table = ($table)addr;
    return acton_gc_scan_entries(addr, table->$class->$GCdescr, TB_ENTRIES(table),
                                 env, (size_t)table->tb_nentries,
                                 &acton_gc_hash_key_value, top, lim);
}

static void B_dict_register_tables(void) {
    $TableG_init_classes(B_dict_tableG_classes, "dict table", B_dict_table_scan);
    for (int64_t size = INIT_SIZE;; size *= 2) {
        // The entries start after the indices, in words from the start of the table
        size_t start = (offsetof(struct $table_struct, tb_indices) + (size_t)size * sizeof(int))
                       / sizeof(GC_word);
        GC_word descr = acton_gc_entries_descriptor(start, 2 * size / 3, &acton_gc_hash_key_value);
        if (descr == 0)
            break;
        B_dict_tableG_classes[__builtin_ctzll(size)].$GCdescr = descr;
    }
}

// A table of size buckets, size a power of two of at least INIT_SIZE, with
// room for 2 * size / 3 entries. The caller fills the counts and the indices.
static $table B_dict_table_new(int64_t size) {
    uint64_t entries = 2 * (uint64_t)size / 3;
    size_t header_bytes = offsetof(struct $table_struct, tb_indices);
    if (entries > INT_MAX || (uint64_t)size > (SIZE_MAX - header_bytes) / sizeof(int))
        RAISE_EXC(&B_dict_allocation_failed_error);
    size_t index_bytes = (size_t)size * sizeof(int);
    if (entries > (SIZE_MAX - header_bytes - index_bytes) / sizeof(struct $entry_struct))
        RAISE_EXC(&B_dict_allocation_failed_error);
    $table table = $TableG_new(header_bytes + index_bytes + (size_t)entries * sizeof(struct $entry_struct),
                               &B_dict_tableG_classes[__builtin_ctzll(size)]);
    table->tb_size = size;
    return table;
}

// Internal routines //////////////////////////////////////////////////////////////////

/*
  Internal routine used when rebuilding the index for a table.
%*/
static void B_dict_build_indices(B_dict_base dict, $table oldtable, $table newtable, $entry_t ep, int64_t n) {
    uint64_t mask = newtable->tb_size - 1;
    for (int ix = 0; ix < n; ix++, ep++) {
        uint64_t hash;
        if (oldtable->tb_size > INIT_SIZE)
            hash = ep->hash;
        else {
            hash = B_hash(dict->hashwit, ep->key);
            ep->hash = hash;
        }
        uint64_t i = hash & mask;
        for (uint64_t perturb = hash; newtable->tb_indices[i] != DKIX_EMPTY;) {
            perturb >>= PERTURB_SHIFT;
            i = mask & (i*5 + perturb + 1);
        }
        newtable->tb_indices[i] = ix;
    }
}

/*
  Restructure the table by allocating a new table and reinserting all
  items again.  When entries have been deleted, the new table may
  actually be smaller than the old one.
*/

static void B_dict_rebuild(B_dict_base d, int64_t newsize) {
    $table newtable = B_dict_table_new(newsize);
    // Read after the allocation, which can collect: a register that held the
    // old table across it could leave a copy in a frame of the collector,
    // which would keep the old table alive at a later collection
    $table oldtable = d->table;
    int64_t numelements = d->numelements;
    newtable->tb_usable = 2 * newsize / 3 - numelements;
    newtable->tb_nentries = numelements;
    memset(newtable->tb_indices, 0xff, (size_t)newsize * sizeof(int));
    $entry_t newentries = TB_ENTRIES(newtable);
    if (numelements > 0) {
        $entry_t oldentries = TB_ENTRIES(oldtable);
        if (oldtable->tb_nentries == numelements) {
            memcpy(newentries, oldentries, numelements*sizeof(struct $entry_struct));
        }
        else {
            $entry_t ep = oldentries;
            for (int i = 0; i < numelements; i++) {
                while (ep->value == DELETED) ep++;
                newentries[i] = *ep++;
            }
        }
        if (newsize > INIT_SIZE)
            B_dict_build_indices(d, oldtable, newtable, newentries, numelements);
    }
    // The new table was filled while only a local held it
    d->table = newtable;
    ACTON_WBAR(d, &d->table, newtable);
}

static int64_t B_dict_bucket_count(uint64_t minimum, int64_t size) {
    while ((uint64_t)size < minimum) {
        if (size > INT64_MAX / 2)
            RAISE_EXC(&B_dict_allocation_failed_error);
        size *= 2;
    }
    return size;
}

static void B_dict_resize(B_dict_base d) {
    B_dict_rebuild(d, B_dict_bucket_count(3 * (uint64_t)d->numelements, INIT_SIZE));
}


// Search index of hash table from offset of entry table
// Only called when the dict is a hashtable (i.e. table->tb_size > INIT_SIZE)
static int64_t B_dict_lookup_index($table table, uint64_t hash, int index) {
    uint64_t mask = (table->tb_size)-1;
    uint64_t perturb = hash;
    uint64_t i = hash & mask;

    for (;;) {
        int ix = table->tb_indices[i];
        if (ix == index) {
            return i;
        }
        if (ix == DKIX_EMPTY) {
            return DKIX_EMPTY;
        }
        perturb >>= PERTURB_SHIFT;
        i = mask & (i*5 + perturb + 1);
    }
    // unreachable
}

// Return the compact entry index and value on a hit, or DKIX_EMPTY on a miss.
// For a hash table hit, also return its bucket if requested. For insertion,
// return the first reusable bucket on a miss, or the append index for a small table.
static inline int B_dict_probe(B_dict_base dict, uint64_t hash, $WORD key, $WORD *res,
                               int64_t *bucket, bool inserting) {
    B_Hashable hashwit = dict->hashwit;
    $table table = dict->table;
    if (!table) {
        *res = NULL;
        //printf("no table\n");
        return DKIX_EMPTY;
    }
    if (table->tb_size == INIT_SIZE) {
        // Ignore hash and do linear search
        if (inserting)
            *bucket = table->tb_nentries;
        for (int ix = 0; ix < table->tb_nentries; ix++) {
            $entry_t entry = &TB_ENTRIES(table)[ix];
            if (entry->value != DELETED && (entry->key == key || (hashwit->$class->__eq__(hashwit, key, entry->key)))) {
                // found an entry with the same or equal key
                *res = entry->value; 
                return ix;
            }
        }
        //printf("failed linear search\n");
        return DKIX_EMPTY;
    } else {
        uint64_t mask = (table->tb_size)-1, i = hash & mask, perturb = hash;
        int64_t first_dummy = DKIX_EMPTY;
        int ix;
        for(;;) {
            ix = table->tb_indices[i];
            // printf("ix = %d\n",ix);
            if (ix == DKIX_EMPTY) {
                if (inserting)
                    *bucket = first_dummy == DKIX_EMPTY ? (int64_t)i : first_dummy;
                *res = NULL;
                return ix;
            }
            if (ix >= 0) {
                $entry_t entry = &TB_ENTRIES(table)[ix];
                if (entry->value != DELETED && (entry->key == key || (entry->hash == hash && hashwit->$class->__eq__(hashwit, key, entry->key)))) {
                    // found an entry with the same or equal key
                    if (bucket)
                        *bucket = i;
                    *res = entry->value;
                    return ix;
                }
            } else if (inserting && first_dummy == DKIX_EMPTY) {
                // Keep searching for an existing key after remembering the first tombstone.
                first_dummy = i;
            }
            perturb >>= PERTURB_SHIFT;
            i = (i*5 + perturb + 1) & mask;
            // printf("collision; perturb is %ld, hash is %ld, mask is %ld, next probe is %ld\n", perturb,  hash, mask, i);
        }
        // this should be unreachable
    }
}

static int B_dict_lookup(B_dict_base dict, uint64_t hash, $WORD key, $WORD *res) {
    return B_dict_probe(dict, hash, key, res, NULL, false);
}

//  Internal function to find slot in index array for an item from its hash
//  when it is known that the key is not present in the dict.
  
static int64_t find_empty_slot($table table, uint64_t hash) {
    if (table->tb_size==INIT_SIZE)
        return table->tb_nentries;
    const uint64_t mask = table->tb_size-1;
    uint64_t i = hash & mask;
    int ix = table->tb_indices[i];
    for (uint64_t perturb = hash; ix >= 0;) {
        perturb >>= PERTURB_SHIFT;
        i = (i*5 + perturb + 1) & mask;
        ix = table->tb_indices[i];
    }
    return i;
}

// The bucket may be reused, but the entry always goes at the end for iteration.
static inline void B_dict_append(B_dict_base dict, int64_t bucket, uint64_t hash,
                                 $WORD key, $WORD value) {
    $table table = dict->table;
    $entry_t ep = &TB_ENTRIES(table)[table->tb_nentries];
    table->tb_indices[bucket] = table->tb_nentries;
    ep->key = key;
    ACTON_WBAR(table, &ep->key, key);
    ep->hash = hash;
    ep->value = value;
    ACTON_WBAR(table, &ep->value, value);
    table->tb_usable--;
    table->tb_nentries++;
    dict->numelements++;
}

static void B_dict_insert(B_dict_base dict, uint64_t hash, $WORD key, $WORD value) {
    if (!dict->table || dict->table->tb_usable <= 0)
        B_dict_resize(dict);
    if (dict->table->tb_size == 2*INIT_SIZE)
        hash = B_hash(dict->hashwit, key);
    $WORD old_value;
    int64_t bucket;
    int ix = B_dict_probe(dict, hash, key, &old_value, &bucket, true);
    if (ix == DKIX_EMPTY) {
        B_dict_append(dict, bucket, hash, key, value);
        return;
    }
    if (old_value != value) {
        $table table = dict->table;
        $WORD *slot = &TB_ENTRIES(table)[ix].value;
        *slot = value;
        ACTON_WBAR(table, slot, value);
    }
}

// Generic dict/idict object implementation ///////////////////////////////////////////////////////

static B_dict_base B_dict_base_new($SuperG_class cls, B_Hashable hashwit,
                                   B_Iterable wit, $WORD iterable) {
    B_dict_base dict = acton_new(sizeof(struct B_dict_base), cls, GC_I_NORMAL);
    dict->hashwit = hashwit;
    dict->numelements = 0;
    dict->table = NULL;
    if (wit && iterable) {
        B_Iterator it = wit->$class->__iter__(wit, iterable);
        $WORD nxt;
        while (it->$class->__next__(it, &nxt)) {
            B_tuple val = (B_tuple)nxt;
            uint64_t hash = dict->table && dict->table->tb_size > INIT_SIZE
                ? B_hash(hashwit, val->components[0]) : 0;
            B_dict_insert(dict, hash, val->components[0], val->components[1]);
        }
    }
    return dict;
}

static B_NoneType B_dict_base_init(B_dict_base dict, B_Hashable hashwit,
                                   B_Iterable wit, $WORD iterable) {
    ACTON_STORE(dict, dict->hashwit, hashwit);
    dict->numelements = 0;
    dict->table = NULL;
    if (wit && iterable) {
        B_Iterator it = wit->$class->__iter__(wit, iterable);
        $WORD nxt;
        while (it->$class->__next__(it, &nxt)) {
            B_tuple val = (B_tuple)nxt;
            uint64_t hash = dict->table && dict->table->tb_size > INIT_SIZE
                ? B_hash(hashwit, val->components[0]) : 0;
            B_dict_insert(dict, hash, val->components[0], val->components[1]);
        }
    }
    return B_None;
}

static bool B_dict_base_bool(B_dict_base self) {
    return self->numelements > 0;
}

B_str B_dict_base_str(B_dict_base self, B_Show keys, B_Show values) {
    B_list parts = B_listD_new(self->numelements);
    B_SequenceD_list wit = B_SequenceD_listG_witness;
    if (self->table) {
        for (int i = 0; i < self->table->tb_nentries; i++) {
            $entry_t entry = &TB_ENTRIES(self->table)[i];
            if (entry->value == DELETED)
                continue;
            B_value key = (B_value)entry->key;
            B_value value = (B_value)entry->value;
            B_str keystr = keys->$class->__repr__(keys, key);
            B_str valuestr = values->$class->__repr__(values, value);
            B_str elem = actStrUnfilled(keystr->nchars + valuestr->nchars + 1,
                                        keystr->nbytes + valuestr->nbytes + 1);
            actStrCopyTo(elem->bytes, keystr);
            elem->bytes[keystr->nbytes] = ':';
            actStrCopyTo(elem->bytes + keystr->nbytes + 1, valuestr);
            wit->$class->append(wit, parts, elem);
        }
    }
    return B_strD_join_par('{', parts, '}');
}

static void B_dict_base_serialize_payload(B_dict_base self, int class_id,
                                          $Serial$state state) {
    int64_t tb_size = self->table ? self->table->tb_size : 0;
    int blobsize = 4 + (tb_size + 1) * sizeof(int) / sizeof($WORD);
    $ROW row = $add_header(class_id, blobsize, state);
    row->blob[0] = ($WORD)self->numelements;
    row->blob[1] = ($WORD)tb_size;
    row->blob[2] = ($WORD)(self->table ? self->table->tb_usable : 0);
    row->blob[3] = ($WORD)(self->table ? self->table->tb_nentries : 0);
    // Empty containers need their Hashable witness too. Traverse it normally
    // so generic/user-defined witnesses retain their fields and sharing.
    $step_serialize(self->hashwit, state);
    if (!self->table)
        return;
    memcpy(&row->blob[4], self->table->tb_indices, tb_size * sizeof(int));
    for (int i = 0; i < self->table->tb_nentries; i++) {
        $entry_t entry = &TB_ENTRIES(self->table)[i];
        // Live entries start with a u64 hash. A None row marks a deleted slot;
        // DELETED is an internal pointer sentinel, not a serializable value.
        if (entry->value == DELETED) {
            $step_serialize(NULL, state);
            continue;
        }
        $step_serialize(toB_u64(entry->hash), state);
        $step_serialize(entry->key, state);
        $step_serialize(entry->value, state);
    }
}

static void B_dict_base_serialize(B_dict_base self, int class_id, $Serial$state state) {
    B_int prevkey = (B_int)B_dictD_get(state->done, self, NULL);
    if (prevkey) {
        int64_t pk = fromB_int(prevkey);
        $val_serialize(-class_id, &pk, state);
        return;
    }
    B_dictD_setitem(state->done, self, toB_int(state->row_no));
    B_dict_base_serialize_payload(self, class_id, state);
}

static void B_dict_base_deserialize_payload(B_dict_base res, $ROW row,
                                            $Serial$state state) {
    ACTON_STORE(res, res->hashwit, (B_Hashable)$step_deserialize(state));
    res->numelements = (int64_t)row->blob[0];
    int64_t tb_size = (int64_t)row->blob[1];
    if (tb_size == 0) {
        res->table = NULL;
        return;
    }
    // The collector scans the entries that tb_nentries counts, and inserts
    // fill the tb_usable entries after them, which must all be in the table
    int64_t usable = (int64_t)row->blob[2];
    int64_t nentries = (int64_t)row->blob[3];
    if (tb_size < INIT_SIZE || (tb_size & (tb_size - 1)) != 0 ||
        nentries < 0 || usable < 0 || nentries > 2 * tb_size / 3 - usable)
        RAISE_EXC(&B_dict_invalid_serialized_table_error);
    // The table is filled while only a local holds it, then stored into
    // res, which the --db restore may have allocated in an earlier pass
    $table table = B_dict_table_new(tb_size);
    table->tb_usable = usable;
    table->tb_nentries = nentries;
    memcpy(table->tb_indices, &row->blob[4], tb_size * sizeof(int));
    for (int i = 0; i < table->tb_nentries; i++) {
        $entry_t entry = &TB_ENTRIES(table)[i];
        if (state->row->class_id == NONE_ID) {
            (void)$step_deserialize(state);
            entry->hash = 0;
            entry->key = NULL;
            entry->value = DELETED;
            continue;
        }
        entry->hash = fromB_u64((B_u64)$step_deserialize(state));
        entry->key = $step_deserialize(state);
        entry->value = $step_deserialize(state);
    }
    res->table = table;
    ACTON_WBAR(res, &res->table, table);
}

static B_dict_base B_dict_base_deserialize(B_dict_base res, $SuperG_class cls,
                                           $Serial$state state) {
    $ROW row = state->row;
    state->row = row->next;
    state->row_no++;
    if (row->class_id < 0)
        return (B_dict_base)B_dictD_get(state->done, toB_int((int64_t)row->blob[0]), NULL);

    if (!res)
        res = acton_new(sizeof(struct B_dict_base), cls, GC_I_NORMAL);
    else
        res->$class = cls;
    B_dictD_setitem(state->done, toB_int(state->row_no - 1), res);
    B_dict_base_deserialize_payload(res, row, state);
    return res;
}

// dict object methods ////////////////////////////////////////////////////////////////////////////

B_dict B_dictG_new(B_Hashable hashwit, B_Iterable wit, $WORD iterable) {
    return (B_dict)B_dict_base_new(($SuperG_class)&B_dictG_methods, hashwit, wit, iterable);
}

B_NoneType B_dictD___init__(B_dict self, B_Hashable hashwit, B_Iterable wit, $WORD iterable) {
    return B_dict_base_init((B_dict_base)self, hashwit, wit, iterable);
}

B_NoneType B_dictD_reserve(B_dict self, int64_t n) {
    if (n < 0)
        RAISE_EXC(&B_dict_invalid_reservation_error);

    $table table = self->table;
    if (n <= self->numelements || (table && n - self->numelements <= table->tb_usable))
        return B_None;

    if (n > INT_MAX)
        RAISE_EXC(&B_dict_allocation_failed_error);

    // Round up at a two-thirds load. Rebuild at the current size if
    // reclaiming deleted entries will give the requested insertion budget.
    uint64_t minimum = ((uint64_t)n * 3 + 1) / 2;
    int64_t size = B_dict_bucket_count(minimum, table ? table->tb_size : INIT_SIZE);
    B_dict_rebuild((B_dict_base)self, size);
    return B_None;
}

bool B_dict_bool(B_dict self) {
    return B_dict_base_bool((B_dict_base)self);
}

void B_dictD___serialize__(B_dict self, $Serial$state state) {
    B_dict_base_serialize((B_dict_base)self, DICT_ID, state);
}

B_dict B_dictD___deserialize__(B_dict res, $Serial$state state) {
    return (B_dict)B_dict_base_deserialize((B_dict_base)res,
                                           ($SuperG_class)&B_dictG_methods, state);
}

// Freeze[dict] ////////////////////////////////////////////////////////////////////////////////////

B_idict B_FreezeD_dictD_freeze(B_FreezeD_dict wit, B_dict self) {
    B_idict frozen = (B_idict)self;
    frozen->$class = &B_idictG_methods;
    return frozen;
}

// idict object methods ///////////////////////////////////////////////////////////////////////////

B_idict B_idictG_new(B_Hashable hashwit, B_Iterable wit, $WORD iterable) {
    return (B_idict)B_dict_base_new(($SuperG_class)&B_idictG_methods, hashwit, wit, iterable);
}

B_NoneType B_idictD___init__(B_idict self, B_Hashable hashwit, B_Iterable wit, $WORD iterable) {
    return B_dict_base_init((B_dict_base)self, hashwit, wit, iterable);
}

bool B_idict_bool(B_idict self) {
    return B_dict_base_bool((B_dict_base)self);
}

void B_idictD___serialize__(B_idict self, $Serial$state state) {
    B_dict_base_serialize_payload((B_dict_base)self, IDICT_ID, state);
}

B_idict B_idictD___deserialize__(B_idict res, $Serial$state state) {
    if (!res) {
        res = acton_new(sizeof(struct B_idict), &B_idictG_methods, GC_I_NORMAL);
        B_dictD_setitem(state->done, toB_int(state->row_no - 1), res);
    } else {
        res->$class = &B_idictG_methods;
    }
    $ROW row = state->row;
    state->row = row->next;
    state->row_no++;
    B_dict_base_deserialize_payload((B_dict_base)res, row, state);
    return res;
}

// Generic equality and ordering //////////////////////////////////////////////////////////////////

static bool B_dict_base_rel(bool directfalse, B_Eq valuewit,
                            B_dict_base a, B_dict_base b) {
    if (directfalse)
        return false;
    if (a->numelements == 0)
        return true;
    if (!b->table)
        return false;

    for (int i = 0; i < a->table->tb_nentries; i++) {
        $entry_t entry = &TB_ENTRIES(a->table)[i];
        if (entry->value == DELETED)
            continue;
        uint64_t hash = b->table->tb_size > INIT_SIZE ? B_hash(b->hashwit, entry->key) : 0;
        $WORD other;
        int ix = B_dict_lookup(b, hash, entry->key, &other);
        if (ix < 0 || valuewit->$class->__ne__(valuewit, entry->value, other))
            return false;
    }
    return true;
}

// Ord[dict] wrappers /////////////////////////////////////////////////////////////////////////////

bool B_OrdD_dictD___eq__(B_OrdD_dict wit, B_dict a, B_dict b) {
    if (a == b)
        return true;
    return B_dict_base_rel(a->numelements != b->numelements, wit->W_EqD_BD_OrdD_dict,
                           (B_dict_base)a, (B_dict_base)b);
}

bool B_OrdD_dictD___ne__(B_OrdD_dict wit, B_dict a, B_dict b) {
    return !B_OrdD_dictD___eq__(wit, a, b);
}

bool B_OrdD_dictD___lt__(B_OrdD_dict wit, B_dict a, B_dict b) {
    return B_dict_base_rel(a->numelements >= b->numelements, wit->W_EqD_BD_OrdD_dict,
                           (B_dict_base)a, (B_dict_base)b);
}

bool B_OrdD_dictD___le__(B_OrdD_dict wit, B_dict a, B_dict b) {
    return B_dict_base_rel(a->numelements > b->numelements, wit->W_EqD_BD_OrdD_dict,
                           (B_dict_base)a, (B_dict_base)b);
}

bool B_OrdD_dictD___gt__(B_OrdD_dict wit, B_dict a, B_dict b) {
    return B_OrdD_dictD___lt__(wit, b, a);
}

bool B_OrdD_dictD___ge__(B_OrdD_dict wit, B_dict a, B_dict b) {
    return B_OrdD_dictD___le__(wit, b, a);
}

// Ord[idict] wrappers ////////////////////////////////////////////////////////////////////////////

bool B_OrdD_idictD___eq__(B_OrdD_idict wit, B_idict a, B_idict b) {
    if (a == b)
        return true;
    return B_dict_base_rel(a->numelements != b->numelements, wit->W_EqD_BD_OrdD_idict,
                           (B_dict_base)a, (B_dict_base)b);
}

bool B_OrdD_idictD___ne__(B_OrdD_idict wit, B_idict a, B_idict b) {
    return !B_OrdD_idictD___eq__(wit, a, b);
}

bool B_OrdD_idictD___lt__(B_OrdD_idict wit, B_idict a, B_idict b) {
    return B_dict_base_rel(a->numelements >= b->numelements, wit->W_EqD_BD_OrdD_idict,
                           (B_dict_base)a, (B_dict_base)b);
}

bool B_OrdD_idictD___le__(B_OrdD_idict wit, B_idict a, B_idict b) {
    return B_dict_base_rel(a->numelements > b->numelements, wit->W_EqD_BD_OrdD_idict,
                           (B_dict_base)a, (B_dict_base)b);
}

bool B_OrdD_idictD___gt__(B_OrdD_idict wit, B_idict a, B_idict b) {
    return B_OrdD_idictD___lt__(wit, b, a);
}

bool B_OrdD_idictD___ge__(B_OrdD_idict wit, B_idict a, B_idict b) {
    return B_OrdD_idictD___le__(wit, b, a);
}

// B_MappingD_dict ///////////////////////////////////////////////////////////////

// First, define Iterator class for keys  //////////////////////////////////////////////////////////////////////////////
static B_dict_base B_dict_base_from_iter_src($WORD src) {
    if (src == NULL)
        return NULL;
    $SuperG_class cls = (($Super)src)->$class;
    if (cls == ($SuperG_class)&B_dictG_methods || cls == ($SuperG_class)&B_idictG_methods)
        return (B_dict_base)src;
    RAISE_EXC(&B_dict_invalid_iterator_source_error);
    return NULL;
}

static B_IteratorD_dict B_dict_base_key_iterator_init(B_IteratorD_dict iter, $WORD src, B_dict_base dict) {
    iter->$class = &B_IteratorD_dictG_methods;
    iter->src = src;
    iter->data = dict;
    iter->nxt = 0;
    return iter;
}

B_Iterator $dictD_U_keys_init(B_IteratorD_dict iter, $WORD src) {
    return (B_Iterator)B_dict_base_key_iterator_init(iter, src, (B_dict_base)src);
}

B_Iterator B_dict_base_key_iterator(B_dict_base dict) {
    B_IteratorD_dict iter = acton_new(sizeof(struct B_IteratorD_dict), &B_IteratorD_dictG_methods, GC_I_NORMAL);
    return (B_Iterator)B_dict_base_key_iterator_init(iter, dict, dict);
}

static bool B_IteratorD_dictD_next(B_IteratorD_dict self, $WORD *out) {
    if (!self->data->table)
        return false;
    int i = self->nxt;
    $table table = self->data->table;
    int n = table->tb_nentries;
    while (i < n) {
        $entry_t entry = &TB_ENTRIES(table)[i];
        if (entry->value != DELETED) {
            self->nxt = i + 1;
            *out = entry->key;
            return true;
        }
        i++;
    }
    return false;
}

B_IteratorD_dict B_IteratorD_dictG_new(B_dict dict) {
    return $NEW(B_IteratorD_dict, dict);
}
 
void B_IteratorD_dictD_init(B_IteratorD_dict self, B_dict dict) {
    self->src = dict;
    self->data = (B_dict_base)dict;
    self->nxt = 0;
}


bool B_IteratorD_dictD_bool(B_IteratorD_dict self) {
    return true;
}

B_str B_IteratorD_dictD_str(B_IteratorD_dict self) {
    return $FORMAT("<dict keys iterator object at %p>", self);
}

void B_IteratorD_dictD_serialize(B_IteratorD_dict self, $Serial$state state) {
    $step_serialize(self->src,state);
    $step_serialize(toB_int(self->nxt),state);
}


B_IteratorD_dict B_IteratorD_dict__deserialize(B_IteratorD_dict res, $Serial$state state) {
    if (!res)
        res = $DNEW( B_IteratorD_dict,state);
    ACTON_STORE(res, res->src, $step_deserialize(state));
    ACTON_STORE(res, res->data, B_dict_base_from_iter_src(res->src));
    res->nxt = fromB_int((B_int)$step_deserialize(state));
    return res;
}


struct B_IteratorD_dictG_class B_IteratorD_dictG_methods = {"B_IteratorD_dict",0,UNASSIGNED,($SuperG_class)&B_IteratorG_methods, B_IteratorD_dictD_init,
                                                      B_IteratorD_dictD_serialize, B_IteratorD_dict__deserialize, B_IteratorD_dictD_next
};


B_Iterator B_MappingD_dictD___iter__ (B_MappingD_dict wit, B_dict dict) {
    return (B_Iterator)B_dict_base_key_iterator((B_dict_base)dict);
}

B_dict B_MappingD_dictD___fromiter__ (B_MappingD_dict wit, B_Iterable wit2, $WORD iter) {
    return B_dictG_new(wit->W_HashableD_AD_MappingD_dict, wit2, iter);
}

static int64_t B_dict_base_len(B_dict_base dict) {
    return dict->numelements;
}

bool B_dict_base_contains(B_dict_base dict, $WORD key) {
    if (dict->numelements == 0)
        return false;
    $WORD res;
    uint64_t h = 0;
    if (dict->table->tb_size > INIT_SIZE)
        h = B_hash(dict->hashwit, key);
    return B_dict_lookup(dict, h, key, &res) >= 0;
}

$WORD B_dict_base_get(B_dict_base dict, $WORD key, $WORD deflt) {
    if (!dict->table)
        return deflt;
    uint64_t hash = 0;
    if (dict->table->tb_size > INIT_SIZE)
        hash = B_hash(dict->hashwit, key);
    $WORD res;
    int ix = B_dict_lookup(dict, hash, key, &res);
    if (ix < 0)
        return deflt;
    return res;
}

// Constant messages, so that a raise allocates no message. They are ASCII,
// so nchars is nbytes.
static const char dict_empty_text[] = "getitem: empty dictionary";
static const struct B_str dict_empty_msg = {&B_strG_methods, sizeof dict_empty_text - 1, sizeof dict_empty_text - 1, (unsigned char *)dict_empty_text};
static const char dict_key_text[] = "getitem: key not in dictionary";
static const struct B_str dict_key_msg = {&B_strG_methods, sizeof dict_key_text - 1, sizeof dict_key_text - 1, (unsigned char *)dict_key_text};

$WORD B_dict_base_getitem(B_dict_base dict, $WORD key, B_Show show_key) {
    if (dict->numelements == 0)
        RAISE(B_KeyError, show_key, key, (B_str)&dict_empty_msg);
    uint64_t hash = 0;
    if (dict->table->tb_size > INIT_SIZE)
        hash = B_hash(dict->hashwit, key);
    $WORD res;
    int ix = B_dict_lookup(dict, hash, key, &res);
    if (ix < 0)
        RAISE(B_KeyError, show_key, key, (B_str)&dict_key_msg);
    return res;
}

$WORD B_dict_base_pop(B_dict_base dict, $WORD key, $WORD deflt) {
    if (dict->numelements == 0)
        return deflt;
    $table table = dict->table;
    uint64_t hash = 0;
    if (table->tb_size > INIT_SIZE)
        hash = B_hash(dict->hashwit, key);
    $WORD res;
    int64_t bucket;
    int ix = B_dict_probe(dict, hash, key, &res, &bucket, false);
    if (ix < 0)
        return deflt;
    $entry_t entry = &TB_ENTRIES(table)[ix];
    if (table->tb_size > INIT_SIZE)
        table->tb_indices[bucket] = DKIX_DUMMY;
    res = entry->value;
    entry->key = NULL;
    entry->value = DELETED;
    dict->numelements--;
    if (10 * dict->numelements < dict->table->tb_size)
        B_dict_resize(dict);
    return res;
}

int64_t B_MappingD_dictD___len__(B_MappingD_dict wit, B_dict dict) {
    return B_dict_base_len((B_dict_base)dict);
}

bool B_MappingD_dictD___contains__(B_MappingD_dict wit, B_dict dict, $WORD key) {
    return B_dict_base_contains((B_dict_base)dict, key);
}

bool B_MappingD_dictD___containsnot__(B_MappingD_dict wit, B_dict dict, $WORD key) {
    return !B_MappingD_dictD___contains__(wit, dict, key);
}

$WORD B_MappingD_dictD_get(B_MappingD_dict wit, B_dict dict, $WORD key) {
    return B_dict_base_get((B_dict_base)dict, key, B_None);
}

$WORD B_MappingD_dictD_get_def(B_MappingD_dict wit, B_dict dict, $WORD key, $WORD deflt) {
    return B_dict_base_get((B_dict_base)dict, key, deflt);
}

$WORD B_MappingD_dictD_pop(B_MappingD_dict wit, B_dict dict, $WORD key) {
    return B_dict_base_pop((B_dict_base)dict, key, B_None);
}

$WORD B_MappingD_dictD_pop_def(B_MappingD_dict wit, B_dict dict, $WORD key, $WORD deflt) {
    return B_dict_base_pop((B_dict_base)dict, key, deflt);
}

B_Iterator B_MappingD_dictD_keys (B_MappingD_dict wit, B_dict dict) {
    return (B_Iterator)B_dict_base_key_iterator((B_dict_base)dict);
}

// Iterator classes for values and items

// values iterator
static bool B_IteratorD_dict_values_next(B_IteratorD_dict_values self, $WORD *out) {
    int i = self->nxt;
    $table table = self->data->table;
    if (!table)
        return false;
    int n = table->tb_nentries;
    while (i < n) {
        $entry_t entry = &TB_ENTRIES(table)[i];
        if (entry->value != DELETED) {
            self->nxt = i + 1;
            *out = entry->value;
            return true;
        }
        i++;
    }
    return false;
}
 
B_IteratorD_dict_values B_IteratorD_dict_valuesG_new(B_dict dict) {
    return $NEW(B_IteratorD_dict_values, dict);
}

static B_IteratorD_dict_values B_dict_base_values_iterator_init(B_IteratorD_dict_values iter, $WORD src, B_dict_base dict) {
    iter->$class = &B_IteratorD_dict_valuesG_methods;
    iter->src = src;
    iter->data = dict;
    iter->nxt = 0;
    return iter;
}

B_Iterator $dictD_U_values_init(B_IteratorD_dict_values iter, $WORD src) {
    return (B_Iterator)B_dict_base_values_iterator_init(iter, src, (B_dict_base)src);
}

B_Iterator B_dict_base_values_iterator(B_dict_base dict) {
    B_IteratorD_dict_values iter = acton_new(sizeof(struct B_IteratorD_dict_values), &B_IteratorD_dict_valuesG_methods, GC_I_NORMAL);
    return (B_Iterator)B_dict_base_values_iterator_init(iter, dict, dict);
}
 
void B_IteratorD_dict_values_init(B_IteratorD_dict_values self, B_dict dict) {
    self->src = dict;
    self->data = (B_dict_base)dict;
    self->nxt = 0;
}


bool B_IteratorD_dict_values_bool(B_IteratorD_dict_values self) {
    return true;
}

B_str B_IteratorD_dict_values_str(B_IteratorD_dict_values self) {
    return $FORMAT("<dict values iterator object at %p>", self);
}

void B_IteratorD_dict_values_serialize(B_IteratorD_dict_values self, $Serial$state state) {
    $step_serialize(self->src,state);
    $step_serialize(toB_int(self->nxt),state);
}

B_IteratorD_dict_values B_IteratorD_dict_values_deserialize(B_IteratorD_dict_values res, $Serial$state state) {
    if (!res)
        res = $DNEW(B_IteratorD_dict_values,state);
    ACTON_STORE(res, res->src, $step_deserialize(state));
    ACTON_STORE(res, res->data, B_dict_base_from_iter_src(res->src));
    res->nxt = fromB_int((B_int)$step_deserialize(state));
    return res;
}

struct B_IteratorD_dict_valuesG_class B_IteratorD_dict_valuesG_methods = {"B_IteratorD_dict_values",0,UNASSIGNED,($SuperG_class)&B_IteratorG_methods, B_IteratorD_dict_values_init,
                                                                    B_IteratorD_dict_values_serialize, B_IteratorD_dict_values_deserialize, B_IteratorD_dict_values_next
};

// items iterator
static bool B_IteratorD_dict_items_next(B_IteratorD_dict_items self, $WORD *out) {
    int i = self->nxt;
    $table table = self->data->table;
    if (!table)
        return false;
    int n = table->tb_nentries;
    while (i < n) {
        $entry_t entry = &TB_ENTRIES(table)[i];
        if (entry->value != DELETED) {
            self->nxt = i + 1;
            *out = $NEWTUPLE(2, entry->key, entry->value);
            return true;
        }
        i++;
    }
    return false;
}
 
B_IteratorD_dict_items B_IteratorD_dict_itemsG_new(B_dict dict) {
    return $NEW(B_IteratorD_dict_items, dict);
}

static B_IteratorD_dict_items B_dict_base_items_iterator_init(B_IteratorD_dict_items iter, $WORD src, B_dict_base dict) {
    iter->$class = &B_IteratorD_dict_itemsG_methods;
    iter->src = src;
    iter->data = dict;
    iter->nxt = 0;
    return iter;
}

B_Iterator $dictD_U_items_init(B_IteratorD_dict_items iter, $WORD src) {
    return (B_Iterator)B_dict_base_items_iterator_init(iter, src, (B_dict_base)src);
}

B_Iterator B_dict_base_items_iterator(B_dict_base dict) {
    B_IteratorD_dict_items iter = acton_new(sizeof(struct B_IteratorD_dict_items), &B_IteratorD_dict_itemsG_methods, GC_I_NORMAL);
    return (B_Iterator)B_dict_base_items_iterator_init(iter, dict, dict);
}
 
void B_IteratorD_dict_items_init(B_IteratorD_dict_items self, B_dict dict) {
    self->src = dict;
    self->data = (B_dict_base)dict;
    self->nxt = 0;
}


bool B_IteratorD_dict_items_bool(B_IteratorD_dict_items self) {
    return true;
}

B_str B_IteratorD_dict_items_str(B_IteratorD_dict_items self) {
    return $FORMAT("<dict items iterator object at %p>", self);
}

void B_IteratorD_dict_items_serialize(B_IteratorD_dict_items self, $Serial$state state) {
    $step_serialize(self->src,state);
    $step_serialize(toB_int(self->nxt),state);
}

B_IteratorD_dict_items B_IteratorD_dict_items_deserialize(B_IteratorD_dict_items res, $Serial$state state) {
    if (!res)
        res = $DNEW(B_IteratorD_dict_items,state);
    ACTON_STORE(res, res->src, $step_deserialize(state));
    ACTON_STORE(res, res->data, B_dict_base_from_iter_src(res->src));
    res->nxt = fromB_int((B_int)$step_deserialize(state));
    return res;
}



struct B_IteratorD_dict_itemsG_class B_IteratorD_dict_itemsG_methods = {"B_IteratorD_dict_items",0,UNASSIGNED,($SuperG_class)&B_IteratorG_methods, B_IteratorD_dict_items_init,
                                                                  B_IteratorD_dict_items_serialize, B_IteratorD_dict_items_deserialize, B_IteratorD_dict_items_next
};


B_Iterator B_MappingD_dictD_values (B_MappingD_dict wit, B_dict dict) {
    return (B_Iterator)B_dict_base_values_iterator((B_dict_base)dict);
}

B_Iterator B_MappingD_dictD_items (B_MappingD_dict wit, B_dict dict) {
    return (B_Iterator)B_dict_base_items_iterator((B_dict_base)dict);
}

// IMapping[idict] wrappers ///////////////////////////////////////////////////////////////////////

B_Iterator B_IMappingD_idictD___iter__(B_IMappingD_idict wit, B_idict dict) {
    return (B_Iterator)B_dict_base_key_iterator((B_dict_base)dict);
}

B_idict B_IMappingD_idictD___fromiter__(B_IMappingD_idict wit, B_Iterable wit2, $WORD iter) {
    return B_idictG_new(wit->W_HashableD_AD_IMappingD_idict, wit2, iter);
}

int64_t B_IMappingD_idictD___len__(B_IMappingD_idict wit, B_idict dict) {
    return B_dict_base_len((B_dict_base)dict);
}

bool B_IMappingD_idictD___contains__(B_IMappingD_idict wit, B_idict dict, $WORD key) {
    return B_dict_base_contains((B_dict_base)dict, key);
}

bool B_IMappingD_idictD___containsnot__(B_IMappingD_idict wit, B_idict dict, $WORD key) {
    return !B_IMappingD_idictD___contains__(wit, dict, key);
}

$WORD B_IMappingD_idictD_get(B_IMappingD_idict wit, B_idict dict, $WORD key) {
    return B_dict_base_get((B_dict_base)dict, key, B_None);
}

$WORD B_IMappingD_idictD_get_def(B_IMappingD_idict wit, B_idict dict,
                                 $WORD key, $WORD deflt) {
    return B_dict_base_get((B_dict_base)dict, key, deflt);
}

B_Iterator B_IMappingD_idictD_keys(B_IMappingD_idict wit, B_idict dict) {
    return (B_Iterator)B_dict_base_key_iterator((B_dict_base)dict);
}

B_Iterator B_IMappingD_idictD_values(B_IMappingD_idict wit, B_idict dict) {
    return (B_Iterator)B_dict_base_values_iterator((B_dict_base)dict);
}

B_Iterator B_IMappingD_idictD_items(B_IMappingD_idict wit, B_idict dict) {
    return (B_Iterator)B_dict_base_items_iterator((B_dict_base)dict);
}

B_NoneType B_dict_base_update(B_dict_base dict, B_Iterable wit2, $WORD other) {
    B_Iterator it = wit2->$class->__iter__(wit2,other);
    $WORD next;
    while (it->$class->__next__(it, &next)) {
        B_tuple item = (B_tuple)next;
        B_dict_base_setitem(dict, item->components[0], item->components[1]);
    }
    return B_None;
}

B_NoneType B_MappingD_dictD_update (B_MappingD_dict wit, B_dict dict, B_Iterable wit2, $WORD other) {
    return B_dict_base_update((B_dict_base)dict, wit2, other);
}

B_tuple B_dict_base_popitem(B_dict_base dict) {
    if (dict->numelements == 0)  {
        return NULL;
    }
    $table table = dict->table;
    int ix = table->tb_nentries-1;
    while (ix >= 0) {
        $entry_t entry =  &TB_ENTRIES(table)[ix];
        if (entry->value != DELETED) {
            if (table->tb_size > INIT_SIZE) {
                uint64_t hash = B_hash(dict->hashwit, entry->key);
                int64_t i = B_dict_lookup_index(table, hash, ix);
                table->tb_indices[i] = DKIX_DUMMY;
            }
            dict->numelements--;
            table->tb_nentries = ix;
            B_tuple item = $NEWTUPLE(2,entry->key,entry->value);
            entry->key = NULL;
            entry->value = NULL;
            return item;
        }
        ix--;
    }
    return NULL;
}

B_tuple B_MappingD_dictD_popitem (B_MappingD_dict wit, B_dict dict) {
    return B_dict_base_popitem((B_dict_base)dict);
}

$WORD B_dict_base_setdefault(B_dict_base dict, $WORD key, $WORD deflt) {
    if (!deflt) deflt = B_None;
    uint64_t hash = B_hash(dict->hashwit, key);
    $WORD value;
    int64_t bucket;
    int ix = B_dict_probe(dict, hash, key, &value, &bucket, true);
    if (ix >= 0)
        return value;
    if (!dict->table || dict->table->tb_usable <= 0) {
        // A rebuild changes the indices and invalidates the remembered bucket.
        B_dict_resize(dict);
        bucket = find_empty_slot(dict->table, hash);
    }
    B_dict_append(dict, bucket, hash, key, deflt);
    return deflt;
}

$WORD B_MappingD_dictD_setdefault (B_MappingD_dict wit, B_dict dict, $WORD key, $WORD deflt) {
    return B_dict_base_setdefault((B_dict_base)dict, key, deflt);
}
 

// B_IndexedD_MappingD_dict ///////////////////////////////////////////////////////////////////////

$WORD B_IndexedD_MappingD_dictD___getitem__(B_IndexedD_MappingD_dict wit, B_dict dict, $WORD key) {
    return B_dict_base_getitem((B_dict_base)dict, key, wit->W_ShowD_AD_IIndexed);
}

$WORD B_IIndexedD_MappingD_dictD___getitem__(B_IIndexedD_MappingD_dict wit,
                                             B_dict dict, $WORD key) {
    return B_dict_base_getitem((B_dict_base)dict, key, wit->W_ShowD_AD_IIndexed);
}

B_NoneType B_IndexedD_MappingD_dictD___setitem__ (B_IndexedD_MappingD_dict wit, B_dict dict, $WORD key, $WORD value) {
    return B_dict_base_setitem((B_dict_base)dict, key, value);
}

B_NoneType B_dict_base_delitem(B_dict_base dict, $WORD key) {
    B_dict_base_pop((B_dict_base)dict, key, B_None);
    return B_None;
}

B_NoneType B_IndexedD_MappingD_dictD___delitem__(B_IndexedD_MappingD_dict wit,
                                                 B_dict dict, $WORD key) {
    return B_dict_base_delitem((B_dict_base)dict, key);
}

// IIndexed[IMapping[idict]] //////////////////////////////////////////////////////////////////////

$WORD B_IIndexedD_IMappingD_idictD___getitem__(B_IIndexedD_IMappingD_idict wit,
                                               B_idict dict, $WORD key) {
    return B_dict_base_getitem((B_dict_base)dict, key, wit->W_ShowD_AD_IIndexed);
}

B_NoneType B_dict_base_setitem(B_dict_base dict, $WORD key, $WORD value) {
    uint64_t hash = 0;
    if (dict->table && dict->table->tb_size > INIT_SIZE) {
        hash = B_hash(dict->hashwit, key);
    }
    B_dict_insert((B_dict_base)dict, hash, key, value);
    return B_None;
}


$WORD B_dictD_get(B_dict dict, $WORD key, $WORD deflt) {
    return B_dict_base_get((B_dict_base)dict, key, deflt);
}

$WORD B_dictD_pop(B_dict dict, $WORD key, $WORD deflt) {
    return B_dict_base_pop((B_dict_base)dict, key, deflt);
}

/*
B_dict B_dictD_copy(B_dict dict, B_Hashable hashwit) {
    B_Iterable w = (B_Iterable)B_MappingD_dictG_witness;
    return B_dictG_new(hashwit, w, dict);
}

B_NoneType B_dictD_clear(B_dict dict, B_Hashable hashwit) {
    $table table = NULL;
    dict->numelements = 0;
    return B_None;
}
*/

B_DEFINE_BOOL(dict)
B_DEFINE_BOOL(idict)



B_str B_ShowD_dictD___str__(B_ShowD_dict witness, B_dict self) {
    return B_dict_base_str((B_dict_base)self, witness->W_ShowD_AD_ShowD_dict, witness->W_ShowD_BD_ShowD_dict);
}

B_str B_ShowD_dictD___repr__(B_ShowD_dict witness, B_dict self) {
    return B_dict_base_str((B_dict_base)self, witness->W_ShowD_AD_ShowD_dict, witness->W_ShowD_BD_ShowD_dict);
}

B_str B_idict_str(B_idict self, B_Show keys, B_Show values) {
    B_str contents = B_dict_base_str((B_dict_base)self, keys, values);
    return $FORMAT_len("idict(%s)", 9, contents);
}


B_str B_ShowD_idictD___str__(B_ShowD_idict witness, B_idict self) {
    return B_idict_str(self, witness->W_ShowD_AD_ShowD_idict, witness->W_ShowD_BD_ShowD_idict);
}

B_str B_ShowD_idictD___repr__(B_ShowD_idict witness, B_idict self) {
    return B_idict_str(self, witness->W_ShowD_AD_ShowD_idict, witness->W_ShowD_BD_ShowD_idict);
}
