#include <stdio.h>
#include <gc.h>

void iset_formsQ___ext_init__() {}

// The layouts of base/builtin/slot_table.zig and hash_tree.zig, which no header
// has

struct entry {
    $WORD key;
    uint64_t hash;
};

// Slot 0 has the class
struct table {
    struct $TableG_class *class;
    uint64_t pop_from;
};

struct changed_entry {
    void *class;
    struct entry entry;
};

struct at {
    void *child[32];
};

struct index {
    uint64_t children;
    uint64_t slots;
    void *word[];
};

struct tree {
    void *class;
    struct table *base;
    struct at *at;
    struct index *index;
    int64_t next;
    int64_t changed;
    int64_t shift;
};

#define DELETED (($WORD)1)

static struct entry *entries_of(struct table *t) {
    return (struct entry *)t;
}

static int64_t size_of(struct table *t) {
    return (int64_t)t->class->size;
}

int64_t iset_formsQ_form(B_Hashable wit, B_iset d) {
    return d->table != NULL && d->mask == 0;
}

bool iset_formsQ_same(B_Hashable wit, B_iset a, B_iset b) {
    return a == b;
}

static struct table *table_of(B_iset d) {
    return iset_formsQ_form(NULL, d) ? ((struct tree *)d->table)->base : (struct table *)d->table;
}

bool iset_formsQ_shares_table(B_Hashable wit, B_iset a, B_iset b) {
    return table_of(a) == table_of(b);
}

int64_t iset_formsQ_changes(B_Hashable wit, B_iset d) {
    return iset_formsQ_form(wit, d) ? ((struct tree *)d->table)->changed : 0;
}

B_NoneType iset_formsQ_collect() {
    GC_gcollect();
    return B_None;
}

B_iset iset_formsQ_restored(B_Hashable wit, B_iset d) {
    return (B_iset)B_deserialize(B_serialize(($Serializable)d));
}

B_Iterator iset_formsQ_restore_iterator(B_bytes data) {
    return (B_Iterator)B_deserialize(data);
}

static const char *broken;
static B_Hashable hashing;

#define RULE(condition) do { if (!(condition) && broken == NULL) broken = #condition; } while (0)

// The number of elements of t, each of which its hash leads to
static int64_t check_table(struct table *t) {
    int64_t size = size_of(t);
    RULE(size >= 8 && (size & (size - 1)) == 0);
    if (broken != NULL)
        return 0;
    int64_t live = 0, in_use = 0;
    for (int64_t i = 1; i < size; i++) {
        struct entry *e = &entries_of(t)[i];
        if (e->key == NULL) {
            RULE(e->hash == 0);
            continue;
        }
        in_use++;
        if (e->key == DELETED)
            continue;
        live++;
        RULE(e->hash == B_hash(hashing, e->key));
        // No empty slot is on the way from the hash to the entry
        uint64_t perturb = e->hash, at = e->hash & (size - 1);
        for (int64_t steps = 0; at != (uint64_t)i && broken == NULL; steps++) {
            RULE(at == 0 || entries_of(t)[at].key != NULL);
            RULE(steps < 64 + 2 * size);
            perturb >>= 5;
            at = (at * 5 + 1 + perturb) & (size - 1);
        }
    }
    RULE(5 * in_use < 3 * (size - 1));
    return live;
}

static void check_flat(void *table, int64_t numelements, int64_t fill, uint64_t mask) {
    RULE(table != NULL || (numelements == 0 && fill == 0 && mask == 0));
    if (table == NULL)
        return;
    RULE((int64_t)mask + 1 == size_of(table));
    RULE(check_table(table) == numelements);
    if (broken != NULL)
        return;
    int64_t in_use = 0;
    for (uint64_t i = 1; i <= mask; i++)
        in_use += entries_of(table)[i].key != NULL;
    RULE(fill == in_use);
}

static struct changed_entry *at_get(struct tree *t, int64_t pos) {
    struct at *node = t->at;
    if (pos >> t->shift >= 32)
        return NULL;
    for (int64_t shift = t->shift; node != NULL && shift > 0; shift -= 5)
        node = node->child[(pos >> shift) & 31];
    return node != NULL ? node->child[pos & 31] : NULL;
}

// The number of changes below node, all of them at positions before t->next
static int64_t check_at(struct tree *t, struct at *node, int64_t shift, int64_t pos) {
    int64_t n = 0;
    for (int k = 0; k < 32; k++, pos += (int64_t)1 << shift) {
        if (node->child[k] == NULL)
            continue;
        RULE(pos < t->next);
        n += shift > 0 ? check_at(t, node->child[k], shift - 5, pos) : 1;
    }
    RULE(n > 0);
    return n;
}

// The number of slots below node, each of which is where the hash of the entry
// at its position leads
static int64_t check_index(struct tree *t, struct index *node, int shift, uint64_t low) {
    int slots = shift < 64 ? __builtin_popcount((uint32_t)node->slots) : (int)(uint32_t)node->slots;
    int children = __builtin_popcount((uint32_t)node->children);
    RULE(node->children >> 32 == UINT32_MAX && node->slots >> 32 == UINT32_MAX);
    RULE(shift < 64 ? (node->children & node->slots & UINT32_MAX) == 0 : children == 0);
    RULE(children + slots > 0);
    if (broken != NULL)
        return 0;
    int64_t n = 0;
    int k = 0;
    for (int bit = 0; bit < 32; bit++)
        if (node->children >> bit & 1)
            n += check_index(t, node->word[k++], shift + 5, low | (uint64_t)bit << shift);
    for (int bit = 0; broken == NULL && k < children + slots; bit++) {
        if (shift < 64 && !(node->slots >> bit & 1))
            continue;
        uint64_t slot = (uint64_t)node->word[k++];
        uint64_t path = shift < 64 ? low | (uint64_t)bit << shift : low;
        uint64_t mask = shift < 59 ? ((uint64_t)1 << (shift + 5)) - 1 : UINT64_MAX;
        int64_t pos = slot & UINT32_MAX;
        struct changed_entry *e = at_get(t, pos);
        RULE(pos >= size_of(t->base) && pos < t->next);
        RULE(e != NULL && e->entry.key != DELETED);
        if (broken != NULL)
            return 0;
        RULE((e->entry.hash & mask) == path);
        RULE(slot >> 32 == ((uint64_t)1 << 31 | e->entry.hash >> 33));
        n++;
    }
    // A single slot belongs to the parent
    RULE(shift == 0 || n > 1);
    return n;
}

B_str iset_formsQ_broken_rule(B_Hashable wit, B_iset d) {
    broken = NULL;
    hashing = d->hashwit;
    if (!iset_formsQ_form(wit, d)) {
        check_flat(d->table, d->numelements, d->fill, d->mask);
    } else {
        struct tree *t = (struct tree *)d->table;
        check_table(t->base);
        if (broken != NULL)
            return actStrFromCStringCopy(broken);
        RULE(t->at != NULL && t->shift % 5 == 0 && t->next >= size_of(t->base));
        if (broken == NULL)
            RULE(check_at(t, t->at, t->shift, 0) == t->changed);
        RULE(t->changed <= d->numelements / 4 + 16);
        RULE(at_get(t, 0) == NULL);
        int64_t live = 0, new = 0;
        for (int64_t pos = 1; broken == NULL && pos < t->next; pos++) {
            struct changed_entry *e = at_get(t, pos);
            bool in_base = pos < size_of(t->base);
            RULE(e != NULL || in_base);
            if (broken != NULL)
                break;
            struct entry *x = e != NULL ? &e->entry : &entries_of(t->base)[pos];
            if (x->key == NULL || x->key == DELETED)
                continue;
            live++;
            new += !in_base;
            RULE(x->hash == B_hash(hashing, x->key));
            if (in_base)
                RULE(x->key == entries_of(t->base)[pos].key);
        }
        RULE(live == d->numelements);
        if (broken == NULL)
            RULE(t->index != NULL ? check_index(t, t->index, 0, 0) == new : new == 0);
    }
    return actStrFromCStringCopy(broken != NULL ? broken : "");
}

B_str iset_formsQ_broken_set_rule(B_Hashable wit, B_set d) {
    broken = NULL;
    hashing = d->hashwit;
    check_flat(d->table, d->numelements, d->fill, d->mask);
    return actStrFromCStringCopy(broken != NULL ? broken : "");
}

// The words that a hash of d gives to the hasher, computed from the elements
B_NoneType iset_formsQ_hash_elements(B_Hashable wit, B_list elems, B_hasher h) {
    uint64_t sum = UINT64_C(0x1927868237a12d3b);
    uint64_t xors = UINT64_C(0x9e3779b97f4a7c15) ^ elems->length;
    for (int64_t i = 0; i < elems->length; i++) {
        uint64_t hash = B_hash(wit, B_list_at(elems, i));
        sum += hash;
        xors ^= hash + UINT64_C(0x9e3779b97f4a7c15);
    }
    uint64_t parts[3] = { elems->length, sum, xors };
    zig_hash_wyhash_update(h->_hasher, (const uint8_t *)parts, sizeof(parts));
    return B_None;
}
