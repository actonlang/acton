// Immutable dicts. An operator that changes few entries of a large idict makes
// an idict that keeps the hash table of its operand and holds the changes in
// trees, in the way of a persistent hash trie (Bagwell 2001).
//
// A table, a node, an entry or a tree object is filled while a local variable
// holds it, so the stores into it need no write barrier.

static struct B_IndexError B_idict_too_long_error =
    STATIC_EXCEPTION(B_IndexError, "idict: too many entries");

enum {
    IDICT_BITS = 5,
    IDICT_WIDTH = 1 << IDICT_BITS,  // children of a node
    IDICT_HASH_BITS = 64,
    IDICT_COPY_LIMIT = 16,          // a change of at most this many entries copies the table
    IDICT_FEW = 8,                  // a change of up to 1 / IDICT_FEW of the entries is few
    IDICT_NEW_TABLE = 4             // a new table is made at base / IDICT_NEW_TABLE changes
};

// An entry outside a table
struct B_idict_entry {
    struct $TableG_class *$class;
    struct $entry_struct entry;
};
#define B_idict_entryG_GCFIELDS(F, X)         \
    F(struct B_idict_entry, entry.hash, X)    \
    F(struct B_idict_entry, entry.key, X)     \
    F(struct B_idict_entry, entry.value, X)
ACTON_GC_CHECK_FIELDS(struct B_idict_entry, B_idict_entryG_GCFIELDS, 1);

// A node of the tree of changes by position: IDICT_WIDTH nodes, or at shift 0
// struct B_idict_entry objects. NULL stands for no change.
struct B_idict_at {
    void *child[IDICT_WIDTH];
};

// A node of the trie of positions by hash, at a shift of the hash: a child for
// each bit of the hash at shift that children has, and a slot for each that
// slots has. word holds the children in the order of their bits and then the
// slots. A slot is bit 63, the high 31 bits of the hash at bits 32 to 62, and
// a position. The high 32 bits of children and slots are set, so that no word
// but a child looks like a pointer to the collector. At shift IDICT_HASH_BITS
// or more all hashes are equal, and slots holds the number of slots.
struct B_idict_index {
    uint64_t children;
    uint64_t slots;
    void *word[];
};

// The entries of an idict with changes. An entry has a position, and the
// entries follow each other by position in an iteration. The entries of base,
// the table that the changes started from, have the positions 0 to
// base->tb_nentries - 1. at holds what differs from base: replaced entries,
// marks of deleted ones and the new entries, which come after those of base.
// index holds the positions of the new entries. tb_size is 0, in the place of
// the size of a table.
struct B_idict_tree {
    struct $TableG_class *$class;
    int64_t tb_size;
    $table base;
    struct B_idict_at *at;
    struct B_idict_index *index;
    int64_t next;                   // the first unused position
    int64_t changed;                // the number of positions that at holds
    int64_t shift;                  // of the root of at
};
#define B_idict_treeG_GCFIELDS(F, X)    \
    F(struct B_idict_tree, tb_size, X)  \
    F(struct B_idict_tree, base, X)     \
    F(struct B_idict_tree, at, X)       \
    F(struct B_idict_tree, index, X)    \
    F(struct B_idict_tree, next, X)     \
    F(struct B_idict_tree, changed, X)  \
    F(struct B_idict_tree, shift, X)
ACTON_GC_CHECK_FIELDS(struct B_idict_tree, B_idict_treeG_GCFIELDS, 1);
_Static_assert(offsetof(struct B_idict_tree, tb_size) == offsetof(struct $table_struct, tb_size),
               "the size of a table and of an idict tree must be in one place");

static struct $TableG_class B_idict_entryG_class = {"idict entry", 0, 0};
static struct $TableG_class B_idict_treeG_class = {"idict tree", 0, 0};

static void B_idict_describe(void) {
    ACTON_GC_DESCRIBE(&B_idict_entryG_class, struct B_idict_entry, B_idict_entryG_GCFIELDS);
    ACTON_GC_DESCRIBE(&B_idict_treeG_class, struct B_idict_tree, B_idict_treeG_GCFIELDS);
}

static struct B_idict_entry B_idict_deleted = {&B_idict_entryG_class, {0, NULL, DELETED}};

static void *idict_alloc_node(size_t size) {
    void *node = acton_malloc(size);
    if (node == NULL)
        RAISE_EXC(&B_dict_allocation_failed_error);
    return node;
}

static struct B_idict_entry *idict_entry_new(uint64_t hash, $WORD key, $WORD value) {
    struct B_idict_entry *e = acton_new(sizeof(struct B_idict_entry), &B_idict_entryG_class,
                                        ACTON_GC_KIND(struct B_idict_entry, B_idict_entryG_GCFIELDS));
    e->entry = (struct $entry_struct){hash, key, value};
    return e;
}

static bool idict_is_changed(B_idict d) {
    return d->table != NULL && d->table->tb_size == 0;
}

static struct B_idict_tree *idict_tree(B_idict d) {
    return (struct B_idict_tree *)d->table;
}

static B_idict idict_value(B_Hashable hashwit, int64_t numelements, $table table) {
    B_idict d = acton_new(sizeof(struct B_idict), &B_idictG_methods,
                          ACTON_GC_KIND(struct B_idict, B_idictG_GCFIELDS));
    d->hashwit = hashwit;
    d->numelements = numelements;
    d->table = table;
    return d;
}

// Hashes //////////////////////////////////////////////////////////////////////////////////////////

// Whether a and b hash and compare keys alike. Two witnesses of one class do if
// they hold no other witnesses.
static bool idict_same_hashing(B_Hashable a, B_Hashable b) {
    return a == b || (a->$class == b->$class && a->$class->$GCdescr == GC_DS_BITMAP);
}

// Whether the entries of d hold the hashes of their keys, which the entries of
// a table of INIT_SIZE buckets may not
static bool idict_has_hashes(B_idict d) {
    return d->table != NULL && d->table->tb_size != INIT_SIZE;
}

// Flat idicts /////////////////////////////////////////////////////////////////////////////////////

// The index of the entry with key in table, or a negative number. hash is not
// read if the table has INIT_SIZE buckets.
static inline int idict_table_find($table table, B_Hashable hashwit, uint64_t hash, $WORD key) {
    struct B_dict_base d = {.hashwit = hashwit, .table = table};
    $WORD value;
    return B_dict_lookup(&d, hash, key, &value);
}

// The number of buckets of a table for n entries
static int64_t idict_table_size(int64_t n) {
    return B_dict_bucket_count(((uint64_t)n * 3 + 1) / 2, INIT_SIZE);
}

// Entries by position /////////////////////////////////////////////////////////////////////////////

static int64_t idict_base_size(const struct B_idict_tree *t) {
    return t->base != NULL ? t->base->tb_nentries : 0;
}

// What t has at pos in place of the entry of its table, or NULL
static struct B_idict_entry *idict_at_get(const struct B_idict_tree *t, int64_t pos) {
    const struct B_idict_at *node = t->at;
    int64_t shift = t->shift;
    if (pos >> shift >= IDICT_WIDTH)
        return NULL;
    for (; node != NULL && shift > 0; shift -= IDICT_BITS)
        node = node->child[(pos >> shift) & (IDICT_WIDTH - 1)];
    return node != NULL ? node->child[pos & (IDICT_WIDTH - 1)] : NULL;
}

// node, which is at shift, with e at pos. *added tells whether it had nothing
// there.
static struct B_idict_at *idict_at_node_set(const struct B_idict_at *node, int64_t shift,
                                            int64_t pos, struct B_idict_entry *e, bool *added) {
    int k = (int)(pos >> shift) & (IDICT_WIDTH - 1);
    void *old = node != NULL ? node->child[k] : NULL;
    void *child = e;
    if (shift > 0)
        child = idict_at_node_set(old, shift - IDICT_BITS, pos, e, added);
    else
        *added = old == NULL;
    struct B_idict_at *res = idict_alloc_node(sizeof(struct B_idict_at));
    if (node != NULL)
        *res = *node;
    res->child[k] = child;
    return res;
}

// Give the root of t->at the shift, which is at least its own
static void idict_at_raise(struct B_idict_tree *t, int64_t shift) {
    for (; t->shift < shift; t->shift += IDICT_BITS) {
        if (t->at == NULL)
            continue;
        struct B_idict_at *above = idict_alloc_node(sizeof(struct B_idict_at));
        above->child[0] = t->at;
        t->at = above;
    }
}

static void idict_at_set(struct B_idict_tree *t, int64_t pos, struct B_idict_entry *e) {
    int64_t shift = t->shift;
    while (pos >> shift >= IDICT_WIDTH)
        shift += IDICT_BITS;
    idict_at_raise(t, shift);
    bool added;
    t->at = idict_at_node_set(t->at, t->shift, pos, e, &added);
    t->changed += added;
}

// Positions by hash ///////////////////////////////////////////////////////////////////////////////

static uint64_t idict_slot(uint64_t hash, int64_t pos) {
    return (uint64_t)1 << 63 | hash >> 33 << 32 | (uint64_t)pos;
}

static int64_t idict_slot_pos(void *slot) {
    return (int64_t)((uint64_t)slot & UINT32_MAX);
}

// The bit in children or slots of hash at shift
static uint64_t idict_bit(uint64_t hash, int shift) {
    return (uint64_t)1 << ((hash >> shift) & (IDICT_WIDTH - 1));
}

static int idict_count(uint64_t bits) {
    return __builtin_popcount((uint32_t)bits);
}

static struct B_idict_index *idict_index_new(uint64_t children, uint64_t slots, int words) {
    struct B_idict_index *node = idict_alloc_node(sizeof(struct B_idict_index) + words * sizeof(void *));
    node->children = children | (uint64_t)UINT32_MAX << 32;
    node->slots = slots | (uint64_t)UINT32_MAX << 32;
    return node;
}

static int idict_index_words(const struct B_idict_index *node, int shift) {
    return shift < IDICT_HASH_BITS ? idict_count(node->children) + idict_count(node->slots)
                                   : (int)(uint32_t)node->slots;
}

// The new entry of t with key, and its position in *pos, or NULL
static struct B_idict_entry *idict_index_find(const struct B_idict_tree *t, B_Hashable hashwit,
                                              uint64_t hash, $WORD key, int64_t *pos) {
    const struct B_idict_index *node = t->index;
    uint64_t want = idict_slot(hash, 0) >> 32;
    int shift = 0, first, n = 1;
    for (;; shift += IDICT_BITS) {
        if (node == NULL)
            return NULL;
        first = idict_count(node->children);
        if (shift >= IDICT_HASH_BITS) {
            n = (int)(uint32_t)node->slots;
            break;
        }
        uint64_t bit = idict_bit(hash, shift);
        if (node->children & bit) {
            node = node->word[idict_count(node->children & (bit - 1))];
            continue;
        }
        if (!(node->slots & bit))
            return NULL;
        first += idict_count(node->slots & (bit - 1));
        break;
    }
    for (int k = first; k < first + n; k++) {
        void *slot = node->word[k];
        if ((uint64_t)slot >> 32 != want)
            continue;
        struct B_idict_entry *e = idict_at_get(t, idict_slot_pos(slot));
        if (e->entry.key == key ||
            (e->entry.hash == hash && hashwit->$class->__eq__(hashwit, key, e->entry.key))) {
            *pos = idict_slot_pos(slot);
            return e;
        }
    }
    return NULL;
}

// node, which has words words, with the n of them from from on replaced by
// with, or by nothing if with is NULL
static struct B_idict_index *idict_index_splice(const struct B_idict_index *node, uint64_t children,
                                                uint64_t slots, int words, int from, int n, void *with) {
    int with_n = with != NULL;
    struct B_idict_index *res = idict_index_new(children, slots, words - n + with_n);
    memcpy(res->word, node->word, from * sizeof(void *));
    if (with != NULL)
        res->word[from] = with;
    memcpy(res->word + from + with_n, node->word + from + n, (words - from - n) * sizeof(void *));
    return res;
}

// node, which is at shift and can be NULL, with the slot of a new key
static struct B_idict_index *idict_index_add(const struct B_idict_tree *t, const struct B_idict_index *node,
                                             int shift, uint64_t hash, void *slot) {
    bool equal = shift >= IDICT_HASH_BITS;
    uint64_t bit = equal ? 1 : idict_bit(hash, shift);
    if (node == NULL) {
        struct B_idict_index *res = idict_index_new(0, bit, 1);
        res->word[0] = slot;
        return res;
    }
    int words = idict_index_words(node, shift);
    if (equal)
        return idict_index_splice(node, 0, words + 1, words, words, 0, slot);
    int c = idict_count(node->children & (bit - 1));
    int s = idict_count(node->children) + idict_count(node->slots & (bit - 1));
    if (node->children & bit) {
        void *child = idict_index_add(t, node->word[c], shift + IDICT_BITS, hash, slot);
        return idict_index_splice(node, node->children, node->slots, words, c, 1, child);
    }
    if (!(node->slots & bit))
        return idict_index_splice(node, node->children, node->slots | bit, words, s, 0, slot);
    // The slot of another key is there, and both go into a child
    void *other = node->word[s];
    uint64_t other_hash = idict_at_get(t, idict_slot_pos(other))->entry.hash;
    struct B_idict_index *child = idict_index_add(t, NULL, shift + IDICT_BITS, other_hash, other);
    child = idict_index_add(t, child, shift + IDICT_BITS, hash, slot);
    struct B_idict_index *res = idict_index_new(node->children | bit, node->slots & ~bit, words);
    memcpy(res->word, node->word, c * sizeof(void *));
    res->word[c] = child;
    memcpy(res->word + c + 1, node->word + c, (s - c) * sizeof(void *));
    memcpy(res->word + s + 1, node->word + s + 1, (words - s - 1) * sizeof(void *));
    return res;
}

// node, which is at shift, without the slot of the entry at pos. NULL if it was
// the only one. A child that is left with one slot gives it to its parent.
static struct B_idict_index *idict_index_remove(const struct B_idict_index *node, int shift,
                                                uint64_t hash, int64_t pos) {
    int words = idict_index_words(node, shift);
    if (words == 1 && idict_count(node->children) == 0)
        return NULL;
    if (shift >= IDICT_HASH_BITS) {
        int k = 0;
        while (idict_slot_pos(node->word[k]) != pos)
            k++;
        return idict_index_splice(node, 0, words - 1, words, k, 1, NULL);
    }
    uint64_t bit = idict_bit(hash, shift);
    int c = idict_count(node->children & (bit - 1));
    int s = idict_count(node->children) + idict_count(node->slots & (bit - 1));
    if (node->slots & bit)
        return idict_index_splice(node, node->children, node->slots & ~bit, words, s, 1, NULL);
    // A child has at least two slots below it, so one is left
    struct B_idict_index *child = idict_index_remove(node->word[c], shift + IDICT_BITS, hash, pos);
    if (idict_count(child->children) != 0 || idict_index_words(child, shift + IDICT_BITS) != 1)
        return idict_index_splice(node, node->children, node->slots, words, c, 1, child);
    struct B_idict_index *res = idict_index_new(node->children & ~bit, node->slots | bit, words);
    memcpy(res->word, node->word, c * sizeof(void *));
    memcpy(res->word + c, node->word + c + 1, (s - c - 1) * sizeof(void *));
    res->word[s - 1] = child->word[0];
    memcpy(res->word + s, node->word + s, (words - s) * sizeof(void *));
    return res;
}

// Trees ///////////////////////////////////////////////////////////////////////////////////////////

// The entry of t with key, and its position in *pos, or NULL
static $entry_t idict_tree_find(const struct B_idict_tree *t, B_Hashable hashwit,
                                uint64_t hash, $WORD key, int64_t *pos) {
    int ix = idict_table_find(t->base, hashwit, hash, key);
    if (ix >= 0) {
        *pos = ix;
        struct B_idict_entry *e = idict_at_get(t, ix);
        if (e == NULL)
            return &TB_ENTRIES(t->base)[ix];
        if (e->entry.value != DELETED)
            return &e->entry;
    }
    struct B_idict_entry *e = idict_index_find(t, hashwit, hash, key, pos);
    return e != NULL ? &e->entry : NULL;
}

// The tree that a change of d, which has more than INIT_SIZE entries, starts
// from. A flat d is the base of the tree.
static struct B_idict_tree idict_tree_open(B_idict d) {
    if (idict_is_changed(d))
        return *idict_tree(d);
    return (struct B_idict_tree){.$class = &B_idict_treeG_class, .base = d->table,
                                 .next = d->table->tb_nentries};
}

static void idict_tree_append(struct B_idict_tree *t, uint64_t hash, $WORD key, $WORD value) {
    // A slot has 32 bits for the position
    if (t->next > UINT32_MAX)
        RAISE_EXC(&B_idict_too_long_error);
    int64_t pos = t->next++;
    idict_at_set(t, pos, idict_entry_new(hash, key, value));
    t->index = idict_index_add(t, t->index, 0, hash, (void *)idict_slot(hash, pos));
}

static void idict_tree_replace(struct B_idict_tree *t, int64_t pos, $entry_t old, $WORD value) {
    idict_at_set(t, pos, idict_entry_new(old->hash, old->key, value));
}

static void idict_tree_delete(struct B_idict_tree *t, int64_t pos, $entry_t old) {
    idict_at_set(t, pos, &B_idict_deleted);
    if (pos >= idict_base_size(t))
        t->index = idict_index_remove(t->index, 0, old->hash, pos);
}

// Lookups /////////////////////////////////////////////////////////////////////////////////////////

// The entry of d, which has changes, with key, or NULL
static __attribute__((noinline)) $entry_t idict_find_changed(B_idict d, $WORD key) {
    int64_t pos;
    return idict_tree_find(idict_tree(d), d->hashwit, B_hash(d->hashwit, key), key, &pos);
}

// Whether d has key, and the value in *value if so. A flat idict is looked up
// as a dict is, and the lookup in the trees is out of line to keep the frame
// of this one small.
static inline bool idict_lookup(B_idict d, $WORD key, $WORD *value) {
    $table table = d->table;
    if (table == NULL)
        return false;
    uint64_t hash = 0;
    if (table->tb_size > INIT_SIZE) {
        hash = B_hash(d->hashwit, key);
    } else if (table->tb_size == 0) {
        $entry_t e = idict_find_changed(d, key);
        if (e != NULL)
            *value = e->value;
        return e != NULL;
    }
    return B_dict_lookup((B_dict_base)d, hash, key, value) >= 0;
}

// The entry of d with the key of e, or NULL. hashed tells whether e holds the
// hash that d has for the key.
static $entry_t idict_find_entry(B_idict d, $entry_t e, bool hashed) {
    if (d->table == NULL)
        return NULL;
    uint64_t hash = hashed ? e->hash : idict_has_hashes(d) ? B_hash(d->hashwit, e->key) : 0;
    if (idict_is_changed(d)) {
        int64_t pos;
        return idict_tree_find(idict_tree(d), d->hashwit, hash, e->key, &pos);
    }
    int ix = idict_table_find(d->table, d->hashwit, hash, e->key);
    return ix >= 0 ? &TB_ENTRIES(d->table)[ix] : NULL;
}

bool B_idict_bool(B_idict self) {
    return self->numelements > 0;
}

bool B_idict_contains(B_idict d, $WORD key) {
    $WORD value;
    return idict_lookup(d, key, &value);
}

$WORD B_idict_get(B_idict d, $WORD key, $WORD deflt) {
    $WORD value;
    return idict_lookup(d, key, &value) ? value : deflt;
}

$WORD B_idict_getitem(B_idict d, $WORD key, B_Show show_key) {
    $WORD value;
    if (!idict_lookup(d, key, &value))
        RAISE(B_KeyError, show_key, key, (B_str)(d->numelements == 0 ? &dict_empty_msg : &dict_key_msg));
    return value;
}

// Iteration ///////////////////////////////////////////////////////////////////////////////////////

// The entries of a flat src are one run
void B_idict_iter_start(B_IteratorD_idict it, B_idict src) {
    $table table = src->table;
    it->src = src;
    it->nxt = 0;
    it->run_end = 0;
    it->base = 0;
    it->leaf = 0;
    if (table == NULL) {
        it->end = 0;
    } else if (table->tb_size != 0) {
        it->end = table->tb_nentries;
        it->run_end = it->end;
        it->base = (uintptr_t)TB_ENTRIES(table);
    } else {
        it->end = idict_tree(src)->next;
    }
}

// Whether src has positions from nxt on, and if so, a run of them set in
// run_end, base and leaf
static bool idict_iter_run(B_IteratorD_idict it) {
    int64_t nxt = it->nxt;
    if (nxt >= it->end)
        return false;
    if (!idict_is_changed(it->src)) {
        // it was restored
        B_idict_iter_start(it, it->src);
        it->nxt = nxt;
        return nxt < it->end;
    }
    struct B_idict_tree *t = idict_tree(it->src);
    it->base = (uintptr_t)TB_ENTRIES(t->base);
    int64_t shift = t->shift;
    bool above = nxt >> shift >= IDICT_WIDTH;
    struct B_idict_at *node = above ? NULL : t->at;
    for (; node != NULL && shift > 0; shift -= IDICT_BITS)
        node = node->child[(nxt >> shift) & (IDICT_WIDTH - 1)];
    it->leaf = (uintptr_t)node;
    if (above)
        it->run_end = it->end;
    else if (node != NULL)
        it->run_end = (nxt | (IDICT_WIDTH - 1)) + 1;
    else
        // The missing node is at shift
        it->run_end = ((nxt >> (shift + IDICT_BITS)) + 1) << (shift + IDICT_BITS);
    if (it->run_end > it->end)
        it->run_end = it->end;
    return true;
}

// The entry at pos, which is in the run
static inline $entry_t idict_iter_entry(B_IteratorD_idict it, int64_t pos) {
    $entry_t e = ($entry_t)it->base + pos;
    if (it->leaf == 0)
        return e;
    // Whether an entry is changed is hard to predict, so this is no branch
    struct B_idict_entry *changed = ((struct B_idict_at *)it->leaf)->child[pos & (IDICT_WIDTH - 1)];
    return __builtin_unpredictable(changed != NULL) ? &changed->entry : e;
}

// Move nxt to the next entry that is not deleted. Whether there is one. Out of
// line, so that the common step of an iteration needs no frame.
static __attribute__((noinline)) bool idict_iter_seek(B_IteratorD_idict it) {
    while (it->nxt < it->run_end || idict_iter_run(it)) {
        if (idict_iter_entry(it, it->nxt)->value != DELETED)
            return true;
        it->nxt++;
    }
    return false;
}

// The next entry, or NULL if the run is at its end or the entry is deleted
static inline $entry_t idict_iter_step(B_IteratorD_idict it) {
    int64_t pos = it->nxt;
    if (pos >= it->run_end)
        return NULL;
    $entry_t e = idict_iter_entry(it, pos);
    if (e->value == DELETED)
        return NULL;
    it->nxt = pos + 1;
    return e;
}

// The next entry, or NULL
static inline $entry_t idict_iter_next(B_IteratorD_idict it) {
    $entry_t e = idict_iter_step(it);
    if (e == NULL && idict_iter_seek(it))
        e = idict_iter_step(it);
    return e;
}

// Tables //////////////////////////////////////////////////////////////////////////////////////////

// A table with the entries of d, without deleted ones, and with room for more
// entries
static $table idict_table(B_idict d, int64_t room) {
    int64_t size = idict_table_size(d->numelements + room);
    struct B_dict_base res = {.hashwit = d->hashwit};
    if (!idict_is_changed(d)) {
        res.numelements = d->numelements;
        res.table = d->table;
        B_dict_rebuild(&res, size);
        return res.table;
    }
    B_dict_rebuild(&res, size);
    struct B_IteratorD_idict it;
    B_idict_iter_start(&it, d);
    for ($entry_t e; (e = idict_iter_next(&it)) != NULL;)
        B_dict_append(&res, find_empty_slot(res.table, e->hash), e->hash, e->key, e->value);
    return res.table;
}

// A flat idict that is being built: d has its entries, in a table that no
// other value holds if own is set
struct idict_draft {
    struct B_dict_base d;
    bool own;
};

// Give w a table of its own with room for more entries, at the same indices
// unless it lacks the room
static void idict_draft_own(struct idict_draft *w, int64_t room) {
    $table old = w->d.table;
    if (old != NULL && old->tb_usable >= room) {
        if (w->own)
            return;
        $table table = B_dict_table_new(old->tb_size);
        size_t from = offsetof(struct $table_struct, tb_usable);
        memcpy((char *)table + from, (char *)old + from,
               (char *)&TB_ENTRIES(old)[old->tb_nentries] - (char *)old - from);
        w->d.table = table;
    } else {
        B_dict_rebuild(&w->d, idict_table_size(w->d.numelements + room));
    }
    w->own = true;
}

static uint64_t idict_draft_hash(struct idict_draft *w, $entry_t e, bool hashed) {
    if (w->d.table == NULL || w->d.table->tb_size == INIT_SIZE)
        return 0;
    return hashed ? e->hash : B_hash(w->d.hashwit, e->key);
}

// Add an entry with the key and value of e, whose key w does not have. room is
// the number of entries that w is expected to get, this one included.
static void idict_draft_append(struct idict_draft *w, $entry_t e, bool hashed, int64_t room) {
    if (!w->own || w->d.table == NULL || w->d.table->tb_usable == 0)
        idict_draft_own(w, room > 0 ? room : 1);
    uint64_t hash = idict_draft_hash(w, e, hashed);
    B_dict_append(&w->d, find_empty_slot(w->d.table, hash), hash, e->key, e->value);
}

static void idict_draft_replace(struct idict_draft *w, int ix, $WORD value) {
    if (TB_ENTRIES(w->d.table)[ix].value == value)
        return;
    idict_draft_own(w, 0);
    TB_ENTRIES(w->d.table)[ix].value = value;
}

static void idict_draft_delete(struct idict_draft *w, int ix) {
    idict_draft_own(w, 0);
    $table table = w->d.table;
    $entry_t e = &TB_ENTRIES(table)[ix];
    if (table->tb_size > INIT_SIZE)
        table->tb_indices[B_dict_lookup_index(table, e->hash, ix)] = DKIX_DUMMY;
    e->key = NULL;
    e->value = DELETED;
    w->d.numelements--;
}

// The value of w, which was made from a
static B_idict idict_draft_value(struct idict_draft *w, B_idict a) {
    if (!w->own)
        return a;
    int64_t n = w->d.numelements;
    if (n == 0)
        return idict_value(w->d.hashwit, 0, NULL);
    if (2 * n < w->d.table->tb_nentries || 4 * idict_table_size(n) <= w->d.table->tb_size)
        B_dict_rebuild(&w->d, idict_table_size(n));
    return idict_value(w->d.hashwit, n, w->d.table);
}

// The value of n entries in t, which was made from a. It gets a new table when
// t holds many changes, so that a chain of changes makes one in every
// base / IDICT_NEW_TABLE of them.
static B_idict idict_tree_value(const struct B_idict_tree *t, int64_t n, B_idict a) {
    if (t->at == (idict_is_changed(a) ? idict_tree(a)->at : NULL))
        return a;
    if (n > 0 && t->changed <= idict_base_size(t) / IDICT_NEW_TABLE + IDICT_COPY_LIMIT) {
        struct B_idict_tree *tree = acton_new(sizeof(struct B_idict_tree), &B_idict_treeG_class,
                                              ACTON_GC_KIND(struct B_idict_tree, B_idict_treeG_GCFIELDS));
        *tree = *t;
        return idict_value(a->hashwit, n, ($table)tree);
    }
    struct B_idict d = {&B_idictG_methods, a->hashwit, n, ($table)t};
    return idict_value(a->hashwit, n, n > 0 ? idict_table(&d, 0) : NULL);
}

// Operators ///////////////////////////////////////////////////////////////////////////////////////

// Whether a change of m of the entries of a is made in a tree
static bool idict_few(B_idict a, int64_t m) {
    return a->numelements > IDICT_COPY_LIMIT && m <= a->numelements / IDICT_FEW + 1;
}

static struct idict_draft idict_draft_open(B_idict a, int64_t room) {
    struct idict_draft w = {{NULL, a->hashwit, a->numelements, a->table}, false};
    if (idict_is_changed(a)) {
        w.d.table = idict_table(a, room);
        w.own = true;
    }
    return w;
}

B_idict B_idict_or(B_idict a, B_idict b) {
    if (b->numelements == 0 || a == b)
        return a;
    if (a->numelements == 0)
        return b;
    B_Hashable hashwit = a->hashwit;
    bool hashed = idict_has_hashes(b) && idict_same_hashing(hashwit, b->hashwit);
    int64_t room = b->numelements;
    struct B_IteratorD_idict it;
    B_idict_iter_start(&it, b);
    if (idict_few(a, room)) {
        struct B_idict_tree t = idict_tree_open(a);
        int64_t n = a->numelements;
        for ($entry_t e; (e = idict_iter_next(&it)) != NULL;) {
            uint64_t hash = hashed ? e->hash : B_hash(hashwit, e->key);
            int64_t pos;
            $entry_t old = idict_tree_find(&t, hashwit, hash, e->key, &pos);
            if (old == NULL) {
                idict_tree_append(&t, hash, e->key, e->value);
                n++;
            } else if (old->value != e->value) {
                idict_tree_replace(&t, pos, old, e->value);
            }
        }
        return idict_tree_value(&t, n, a);
    }
    struct idict_draft w = idict_draft_open(a, room);
    for ($entry_t e; (e = idict_iter_next(&it)) != NULL; room--) {
        int ix = idict_table_find(w.d.table, hashwit, idict_draft_hash(&w, e, hashed), e->key);
        if (ix < 0)
            idict_draft_append(&w, e, hashed, room);
        else
            idict_draft_replace(&w, ix, e->value);
    }
    return idict_draft_value(&w, a);
}

// The entries of a whose key is in b, if in is set, or else not in b. They are
// at most limit.
static B_idict idict_select(B_idict a, B_idict b, bool in, int64_t limit) {
    struct idict_draft w = {{NULL, a->hashwit, 0, NULL}, true};
    bool hashed = idict_has_hashes(a);
    bool same = hashed && idict_has_hashes(b) && idict_same_hashing(a->hashwit, b->hashwit);
    struct B_IteratorD_idict it;
    B_idict_iter_start(&it, a);
    for ($entry_t e; (e = idict_iter_next(&it)) != NULL;)
        if ((idict_find_entry(b, e, same) != NULL) == in)
            idict_draft_append(&w, e, hashed, limit - w.d.numelements);
    return w.d.numelements == a->numelements ? a : idict_draft_value(&w, a);
}

B_idict B_idict_sub(B_idict a, B_idict b) {
    if (a->numelements == 0 || b->numelements == 0)
        return a;
    B_Hashable hashwit = a->hashwit;
    if (b->numelements > a->numelements || (a->numelements > IDICT_COPY_LIMIT && !idict_few(a, b->numelements)))
        return idict_select(a, b, false, a->numelements);
    bool hashed = idict_has_hashes(b) && idict_same_hashing(hashwit, b->hashwit);
    struct B_IteratorD_idict it;
    B_idict_iter_start(&it, b);
    if (idict_few(a, b->numelements)) {
        struct B_idict_tree t = idict_tree_open(a);
        int64_t n = a->numelements;
        for ($entry_t e; (e = idict_iter_next(&it)) != NULL;) {
            uint64_t hash = hashed ? e->hash : B_hash(hashwit, e->key);
            int64_t pos;
            $entry_t old = idict_tree_find(&t, hashwit, hash, e->key, &pos);
            if (old != NULL) {
                idict_tree_delete(&t, pos, old);
                n--;
            }
        }
        return idict_tree_value(&t, n, a);
    }
    struct idict_draft w = idict_draft_open(a, 0);
    for ($entry_t e; (e = idict_iter_next(&it)) != NULL;) {
        int ix = idict_table_find(w.d.table, hashwit, idict_draft_hash(&w, e, hashed), e->key);
        if (ix >= 0)
            idict_draft_delete(&w, ix);
    }
    return idict_draft_value(&w, a);
}

static int idict_compare_positions(const void *a, const void *b) {
    int64_t x = *(const int64_t *)a, y = *(const int64_t *)b;
    return x < y ? -1 : x > y;
}

B_idict B_idict_and(B_idict a, B_idict b) {
    if (a->numelements == 0 || a == b)
        return a;
    if (b->numelements == 0)
        return idict_value(a->hashwit, 0, NULL);
    if (!idict_few(a, b->numelements))
        return idict_select(a, b, true, a->numelements < b->numelements ? a->numelements : b->numelements);
    // The few entries of b are looked up in a and then put in the order of a
    B_Hashable hashwit = a->hashwit;
    bool hashed = idict_has_hashes(b) && idict_same_hashing(hashwit, b->hashwit);
    struct B_idict_tree t = idict_tree_open(a);
    int64_t *found = acton_malloc_atomic(b->numelements * sizeof(int64_t));
    if (found == NULL)
        RAISE_EXC(&B_dict_allocation_failed_error);
    int64_t n = 0;
    struct B_IteratorD_idict it;
    B_idict_iter_start(&it, b);
    for ($entry_t e; (e = idict_iter_next(&it)) != NULL;) {
        uint64_t hash = hashed ? e->hash : B_hash(hashwit, e->key);
        if (idict_tree_find(&t, hashwit, hash, e->key, &found[n]) != NULL)
            n++;
    }
    qsort(found, n, sizeof(int64_t), idict_compare_positions);
    struct idict_draft w = {{NULL, hashwit, 0, NULL}, true};
    for (int64_t i = 0; i < n; i++) {
        struct B_idict_entry *changed = idict_at_get(&t, found[i]);
        idict_draft_append(&w, changed != NULL ? &changed->entry : &TB_ENTRIES(t.base)[found[i]],
                           true, n - i);
    }
    return idict_draft_value(&w, a);
}

B_idict B_idict_xor(B_idict a, B_idict b) {
    if (b->numelements == 0)
        return a;
    if (a->numelements == 0)
        return b;
    B_Hashable hashwit = a->hashwit;
    bool hashed = idict_has_hashes(b) && idict_same_hashing(hashwit, b->hashwit);
    int64_t room = b->numelements;
    struct B_IteratorD_idict it;
    B_idict_iter_start(&it, b);
    if (idict_few(a, room)) {
        struct B_idict_tree t = idict_tree_open(a);
        int64_t n = a->numelements;
        for ($entry_t e; (e = idict_iter_next(&it)) != NULL;) {
            uint64_t hash = hashed ? e->hash : B_hash(hashwit, e->key);
            int64_t pos;
            $entry_t old = idict_tree_find(&t, hashwit, hash, e->key, &pos);
            if (old != NULL) {
                idict_tree_delete(&t, pos, old);
                n--;
            } else {
                idict_tree_append(&t, hash, e->key, e->value);
                n++;
            }
        }
        return idict_tree_value(&t, n, a);
    }
    struct idict_draft w = idict_draft_open(a, room);
    for ($entry_t e; (e = idict_iter_next(&it)) != NULL; room--) {
        int ix = idict_table_find(w.d.table, hashwit, idict_draft_hash(&w, e, hashed), e->key);
        if (ix >= 0)
            idict_draft_delete(&w, ix);
        else
            idict_draft_append(&w, e, hashed, room);
    }
    return idict_draft_value(&w, a);
}

// Comparisons /////////////////////////////////////////////////////////////////////////////////////

// Whether d has the key of e with an equal value. An entry that holds the same
// object as value in both is equal without a comparison, in every form, as the
// parts are that two idicts share.
static bool idict_has_entry(B_idict d, $entry_t e, bool hashed, B_Eq valuewit) {
    $entry_t other = idict_find_entry(d, e, hashed);
    return other != NULL && (other->value == e->value || !valuewit->$class->__ne__(valuewit, e->value, other->value));
}

// Whether d has the entries of t at the positions from pos on that node, at
// shift, stands for. Where other, the node of d there, is the same object, both
// have the same entries.
static bool idict_has_node(B_idict d, const struct B_idict_tree *t, const struct B_idict_at *node,
                           const struct B_idict_at *other, int64_t shift, int64_t pos, B_Eq valuewit) {
    if (node == other)
        return true;
    for (int k = 0; k < IDICT_WIDTH && pos < t->next; k++, pos += (int64_t)1 << shift) {
        void *x = node != NULL ? node->child[k] : NULL;
        void *y = other != NULL ? other->child[k] : NULL;
        if (x == y)
            continue;
        if (shift > 0) {
            if (!idict_has_node(d, t, x, y, shift - IDICT_BITS, pos, valuewit))
                return false;
            continue;
        }
        // d has a change here. Past its table, t can have no entry
        if (x == NULL && pos >= idict_base_size(t))
            continue;
        struct B_idict_entry *changed = x;
        $entry_t e = changed != NULL ? &changed->entry : &TB_ENTRIES(t->base)[pos];
        if (e->value != DELETED && !idict_has_entry(d, e, true, valuewit))
            return false;
    }
    return true;
}

// Whether b has every entry of a
static bool idict_is_part(B_idict a, B_idict b, B_Eq valuewit) {
    if (a->numelements == 0 || a->table == b->table)
        return true;
    if (b->numelements == 0)
        return false;
    bool hashed = idict_has_hashes(a) && idict_has_hashes(b) && idict_same_hashing(a->hashwit, b->hashwit);
    if (hashed) {
        // Idicts that come from one share its table and most of the changes
        struct B_idict_tree t = idict_tree_open(a), u = idict_tree_open(b);
        if (t.base == u.base) {
            idict_at_raise(&t, u.shift);
            idict_at_raise(&u, t.shift);
            return idict_has_node(b, &t, t.at, u.at, t.shift, 0, valuewit);
        }
    }
    struct B_IteratorD_idict it;
    B_idict_iter_start(&it, a);
    for ($entry_t e; (e = idict_iter_next(&it)) != NULL;)
        if (!idict_has_entry(b, e, hashed, valuewit))
            return false;
    return true;
}

bool B_OrdD_idictD___eq__(B_OrdD_idict wit, B_idict a, B_idict b) {
    return a == b || (a->numelements == b->numelements && idict_is_part(a, b, wit->W_EqD_BD_OrdD_idict));
}

bool B_OrdD_idictD___ne__(B_OrdD_idict wit, B_idict a, B_idict b) {
    return !B_OrdD_idictD___eq__(wit, a, b);
}

bool B_OrdD_idictD___lt__(B_OrdD_idict wit, B_idict a, B_idict b) {
    return a->numelements < b->numelements && idict_is_part(a, b, wit->W_EqD_BD_OrdD_idict);
}

bool B_OrdD_idictD___le__(B_OrdD_idict wit, B_idict a, B_idict b) {
    return a->numelements <= b->numelements && idict_is_part(a, b, wit->W_EqD_BD_OrdD_idict);
}

bool B_OrdD_idictD___gt__(B_OrdD_idict wit, B_idict a, B_idict b) {
    return B_OrdD_idictD___lt__(wit, b, a);
}

bool B_OrdD_idictD___ge__(B_OrdD_idict wit, B_idict a, B_idict b) {
    return B_OrdD_idictD___le__(wit, b, a);
}

// Construction, freeze and formatting /////////////////////////////////////////////////////////////

// If iterable is an iterator over all the items of a dict or an idict that
// hashes its keys as hashwit does, the idict it reads, or a flat one with the
// entries of the dict, in *src. The iterator is then at its end.
static bool idict_items_source(B_Hashable hashwit, $WORD iterable, struct B_idict *src) {
    $SuperG_class cls = (($Super)iterable)->$class;
    if (cls == ($SuperG_class)&B_IteratorD_dict_itemsG_methods) {
        B_IteratorD_dict_items it = iterable;
        if (it->nxt != 0 || !idict_same_hashing(hashwit, it->data->hashwit))
            return false;
        *src = (struct B_idict){&B_idictG_methods, hashwit, it->data->numelements, it->data->table};
        if (src->table != NULL)
            it->nxt = (int)src->table->tb_nentries;
        return true;
    }
    if (cls == ($SuperG_class)&B_IteratorD_idict_itemsG_methods) {
        B_IteratorD_idict it = iterable;
        if (it->nxt != 0 || !idict_same_hashing(hashwit, it->src->hashwit))
            return false;
        *src = *it->src;
        src->hashwit = hashwit;
        it->nxt = it->end;
        return true;
    }
    return false;
}

static bool B_dict_base_init_from_items(B_dict_base dict, $WORD iterable) {
    struct B_idict src;
    if (!idict_items_source(dict->hashwit, iterable, &src))
        return false;
    if (src.numelements > 0) {
        $table table = idict_table(&src, src.numelements / 2);
        dict->numelements = src.numelements;
        dict->table = table;
        ACTON_WBAR(dict, &dict->table, table);
    }
    return true;
}

static void idict_draft_put(struct idict_draft *w, $WORD key, $WORD value, int64_t room) {
    struct $entry_struct e = {0, key, value};
    e.hash = idict_draft_hash(w, &e, false);
    int ix = idict_table_find(w->d.table, w->d.hashwit, e.hash, key);
    if (ix >= 0) {
        TB_ENTRIES(w->d.table)[ix].value = value;
        return;
    }
    // A table that grows from INIT_SIZE buckets needs the hash
    bool hashed = w->d.table != NULL && w->d.table->tb_size > INIT_SIZE;
    idict_draft_append(w, &e, hashed, room);
}

B_idict B_idictG_new(B_Hashable hashwit, B_Iterable wit, $WORD iterable) {
    if (!wit || !iterable)
        return idict_value(hashwit, 0, NULL);
    struct B_idict src;
    if (idict_items_source(hashwit, iterable, &src))
        return idict_value(hashwit, src.numelements, src.numelements > 0 ? idict_table(&src, 0) : NULL);
    struct idict_draft w = {{NULL, hashwit, 0, NULL}, true};
    if (wit == (B_Iterable)B_CollectionD_SequenceD_listG_witness) {
        B_list items = iterable;
        for (int64_t i = 0; i < items->length; i++) {
            B_tuple item = items->data[i];
            idict_draft_put(&w, item->components[0], item->components[1], items->length - i);
        }
    } else {
        B_Iterator it = wit->$class->__iter__(wit, iterable);
        $WORD item;
        while (it->$class->__next__(it, &item))
            idict_draft_put(&w, ((B_tuple)item)->components[0], ((B_tuple)item)->components[1],
                            w.d.numelements + 1);
    }
    return idict_value(hashwit, w.d.numelements, w.d.table);
}

B_NoneType B_idictD___init__(B_idict self, B_Hashable hashwit, B_Iterable wit, $WORD iterable) {
    B_idict d = B_idictG_new(hashwit, wit, iterable);
    self->hashwit = d->hashwit;
    self->numelements = d->numelements;
    self->table = d->table;
    return B_None;
}

// The dict becomes the idict
B_idict B_FreezeD_dictD_freeze(B_FreezeD_dict wit, B_dict self) {
    B_idict frozen = (B_idict)self;
    frozen->$class = &B_idictG_methods;
    return frozen;
}

// d as a dict whose table holds its entries
static struct B_dict_base idict_as_dict(B_idict d) {
    return (struct B_dict_base){($SuperG_class)&B_idictG_methods, d->hashwit, d->numelements,
                                idict_is_changed(d) ? idict_table(d, 0) : d->table};
}

B_str B_idict_str(B_idict self, B_Show keys, B_Show values) {
    struct B_dict_base d = idict_as_dict(self);
    return $FORMAT_len("idict(%s)", 9, B_dict_base_str(&d, keys, values));
}

// Serialization ///////////////////////////////////////////////////////////////////////////////////

// An idict is restored flat
void B_idictD___serialize__(B_idict self, $Serial$state state) {
    struct B_dict_base d = idict_as_dict(self);
    B_dict_base_serialize_payload(&d, IDICT_ID, state);
}

B_idict B_idictD___deserialize__(B_idict res, $Serial$state state) {
    if (!res) {
        res = acton_new(sizeof(struct B_idict), &B_idictG_methods,
                        ACTON_GC_KIND(struct B_idict, B_idictG_GCFIELDS));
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

// Iterators ///////////////////////////////////////////////////////////////////////////////////////

// The rest of __next__, where idict_iter_step gave no entry
static __attribute__((noinline)) bool idict_next_after_seek(B_IteratorD_idict self, $WORD *out) {
    return self->nxt < self->end && idict_iter_seek(self) && self->$class->__next__(self, out);
}

static bool B_IteratorD_idict_keysD_next(B_IteratorD_idict self, $WORD *out) {
    $entry_t e = idict_iter_step(self);
    if (e == NULL)
        return idict_next_after_seek(self, out);
    *out = e->key;
    return true;
}

static bool B_IteratorD_idict_valuesD_next(B_IteratorD_idict self, $WORD *out) {
    $entry_t e = idict_iter_step(self);
    if (e == NULL)
        return idict_next_after_seek(self, out);
    *out = e->value;
    return true;
}

static bool B_IteratorD_idict_itemsD_next(B_IteratorD_idict self, $WORD *out) {
    $entry_t e = idict_iter_step(self);
    if (e == NULL)
        return idict_next_after_seek(self, out);
    *out = $NEWTUPLE(2, e->key, e->value);
    return true;
}

static B_IteratorD_idict idict_iter_new(struct B_IteratorD_idictG_class *cls) {
    return acton_new(sizeof(struct B_IteratorD_idict), cls,
                     ACTON_GC_KIND(struct B_IteratorD_idict, B_IteratorD_idictG_GCFIELDS));
}

B_Iterator B_idict_keys(B_idict d) {
    return B_idict_keys_init(idict_iter_new(&B_IteratorD_idict_keysG_methods), d);
}

B_Iterator B_idict_values(B_idict d) {
    return B_idict_values_init(idict_iter_new(&B_IteratorD_idict_valuesG_methods), d);
}

B_Iterator B_idict_items(B_idict d) {
    return B_idict_items_init(idict_iter_new(&B_IteratorD_idict_itemsG_methods), d);
}

// The table that src is restored with holds the entries of an idict with
// changes without the deleted ones, so the next position is the number of
// entries before it. A flat idict keeps its positions.
static void B_IteratorD_idictD_serialize(B_IteratorD_idict self, $Serial$state state) {
    int64_t nxt = self->nxt;
    if (idict_is_changed(self->src)) {
        struct B_IteratorD_idict it;
        B_idict_iter_start(&it, self->src);
        nxt = 0;
        while (idict_iter_next(&it) != NULL && it.nxt <= self->nxt)
            nxt++;
    }
    $step_serialize(self->src, state);
    $step_serialize(toB_int(nxt), state);
}

static B_IteratorD_idict idict_iter_deserialize(B_IteratorD_idict self, struct B_IteratorD_idictG_class *cls,
                                                $Serial$state state) {
    if (!self) {
        self = idict_iter_new(cls);
        $DREGISTER(self, state);
    }
    ACTON_STORE(self, self->src, (B_idict)$step_deserialize(state));
    self->nxt = fromB_int((B_int)$step_deserialize(state));
    // src may not have its entries yet, so the first __next__ sets the rest
    self->end = INT64_MAX;
    self->run_end = 0;
    self->base = 0;
    self->leaf = 0;
    return self;
}

static B_IteratorD_idict B_IteratorD_idict_keysD_deserialize(B_IteratorD_idict self, $Serial$state state) {
    return idict_iter_deserialize(self, &B_IteratorD_idict_keysG_methods, state);
}

static B_IteratorD_idict B_IteratorD_idict_valuesD_deserialize(B_IteratorD_idict self, $Serial$state state) {
    return idict_iter_deserialize(self, &B_IteratorD_idict_valuesG_methods, state);
}

static B_IteratorD_idict B_IteratorD_idict_itemsD_deserialize(B_IteratorD_idict self, $Serial$state state) {
    return idict_iter_deserialize(self, &B_IteratorD_idict_itemsG_methods, state);
}

struct B_IteratorD_idictG_class B_IteratorD_idict_keysG_methods = {
    "B_IteratorD_idict_keys", 0, UNASSIGNED, ($SuperG_class)&B_IteratorG_methods,
    B_idict_iter_start, B_IteratorD_idictD_serialize, B_IteratorD_idict_keysD_deserialize,
    B_IteratorD_idict_keysD_next
};

struct B_IteratorD_idictG_class B_IteratorD_idict_valuesG_methods = {
    "B_IteratorD_idict_values", 0, UNASSIGNED, ($SuperG_class)&B_IteratorG_methods,
    B_idict_iter_start, B_IteratorD_idictD_serialize, B_IteratorD_idict_valuesD_deserialize,
    B_IteratorD_idict_valuesD_next
};

struct B_IteratorD_idictG_class B_IteratorD_idict_itemsG_methods = {
    "B_IteratorD_idict_items", 0, UNASSIGNED, ($SuperG_class)&B_IteratorG_methods,
    B_idict_iter_start, B_IteratorD_idictD_serialize, B_IteratorD_idict_itemsD_deserialize,
    B_IteratorD_idict_itemsD_next
};

// IMapping[idict] wrappers ////////////////////////////////////////////////////////////////////////

B_Iterator B_IMappingD_idictD___iter__(B_IMappingD_idict wit, B_idict dict) {
    return B_idict_keys(dict);
}

B_idict B_IMappingD_idictD___fromiter__(B_IMappingD_idict wit, B_Iterable wit2, $WORD iter) {
    return B_idictG_new(wit->W_HashableD_AD_IMappingD_idict, wit2, iter);
}

int64_t B_IMappingD_idictD___len__(B_IMappingD_idict wit, B_idict dict) {
    return dict->numelements;
}

bool B_IMappingD_idictD___contains__(B_IMappingD_idict wit, B_idict dict, $WORD key) {
    return B_idict_contains(dict, key);
}

bool B_IMappingD_idictD___containsnot__(B_IMappingD_idict wit, B_idict dict, $WORD key) {
    return !B_idict_contains(dict, key);
}

$WORD B_IMappingD_idictD_get(B_IMappingD_idict wit, B_idict dict, $WORD key) {
    return B_idict_get(dict, key, B_None);
}

$WORD B_IMappingD_idictD_get_def(B_IMappingD_idict wit, B_idict dict,
                                 $WORD key, $WORD deflt) {
    return B_idict_get(dict, key, deflt);
}

B_Iterator B_IMappingD_idictD_keys(B_IMappingD_idict wit, B_idict dict) {
    return B_idict_keys(dict);
}

B_Iterator B_IMappingD_idictD_values(B_IMappingD_idict wit, B_idict dict) {
    return B_idict_values(dict);
}

B_Iterator B_IMappingD_idictD_items(B_IMappingD_idict wit, B_idict dict) {
    return B_idict_items(dict);
}

$WORD B_IIndexedD_IMappingD_idictD___getitem__(B_IIndexedD_IMappingD_idict wit,
                                               B_idict dict, $WORD key) {
    return B_idict_getitem(dict, key, wit->W_ShowD_AD_IIndexed);
}

// Logical[idict] and Minus[idict] wrappers ////////////////////////////////////////////////////////

B_idict B_LogicalD_idictD___and__(B_LogicalD_idict wit, B_idict a, B_idict b) {
    return B_idict_and(a, b);
}

B_idict B_LogicalD_idictD___or__(B_LogicalD_idict wit, B_idict a, B_idict b) {
    return B_idict_or(a, b);
}

B_idict B_LogicalD_idictD___xor__(B_LogicalD_idict wit, B_idict a, B_idict b) {
    return B_idict_xor(a, b);
}

B_idict B_MinusD_idictD___sub__(B_MinusD_idict wit, B_idict a, B_idict b) {
    return B_idict_sub(a, b);
}

B_DEFINE_BOOL(idict)

B_str B_ShowD_idictD___str__(B_ShowD_idict witness, B_idict self) {
    return B_idict_str(self, witness->W_ShowD_AD_ShowD_idict, witness->W_ShowD_BD_ShowD_idict);
}

B_str B_ShowD_idictD___repr__(B_ShowD_idict witness, B_idict self) {
    return B_idict_str(self, witness->W_ShowD_AD_ShowD_idict, witness->W_ShowD_BD_ShowD_idict);
}
