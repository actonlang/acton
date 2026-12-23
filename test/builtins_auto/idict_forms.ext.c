#include <stdio.h>
#include <gc.h>

void idict_formsQ___ext_init__() {}

// The layouts of base/builtin/hash_table.zig and hash_tree.zig, which no header has

struct entry {
    $WORD key;
    $WORD value;
    uint64_t hash;
};

struct table {
    struct $TableG_class *class;
    int64_t size;
    int64_t usable;
    int64_t nentries;
    int indices[];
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

#define DELETED_VALUE (($WORD)1)

static struct entry *entries_of(struct table *t) {
    return (struct entry *)&t->indices[t->size];
}

int64_t idict_formsQ_form(B_Hashable wit, B_idict d) {
    return d->table != NULL && ((struct table *)d->table)->class->size == 0;
}

bool idict_formsQ_same(B_Hashable wit, B_idict a, B_idict b) {
    return a == b;
}

static struct table *table_of(B_idict d) {
    return idict_formsQ_form(NULL, d) ? ((struct tree *)d->table)->base : (struct table *)d->table;
}

bool idict_formsQ_shares_table(B_Hashable wit, B_idict a, B_idict b) {
    return table_of(a) == table_of(b);
}

int64_t idict_formsQ_changes(B_Hashable wit, B_idict d) {
    return idict_formsQ_form(wit, d) ? ((struct tree *)d->table)->changed : 0;
}

B_NoneType idict_formsQ_collect() {
    GC_gcollect();
    return B_None;
}

B_idict idict_formsQ_restored(B_Hashable wit, B_idict d) {
    return (B_idict)B_deserialize(B_serialize(($Serializable)d));
}

B_Iterator idict_formsQ_restore_iterator(B_bytes data) {
    return (B_Iterator)B_deserialize(data);
}

static const char *broken;
static B_Hashable hashing;

#define RULE(condition) do { if (!(condition) && broken == NULL) broken = #condition; } while (0)

// The number of live entries of t, each of which its indices lead to
static int64_t check_table(struct table *t) {
    RULE(t->size >= 4 && (t->size & (t->size - 1)) == 0);
    RULE(t->usable >= 0 && t->nentries >= 0 && t->usable + t->nentries <= 2 * t->size / 3);
    if (broken != NULL)
        return 0;
    int64_t live = 0, indexed = 0;
    for (int64_t i = 0; i < t->nentries; i++) {
        struct entry *e = &entries_of(t)[i];
        if (e->value == DELETED_VALUE) {
            RULE(e->key == NULL);
            continue;
        }
        live++;
        if (t->size > 4)
            RULE(e->hash == B_hash(hashing, e->key));
    }
    if (t->size == 4)
        return live;
    for (int64_t i = 0; i < t->size; i++) {
        int ix = t->indices[i];
        RULE(ix >= -2 && ix < t->nentries);
        if (broken != NULL)
            return 0;
        RULE(ix < 0 || entries_of(t)[ix].value != DELETED_VALUE);
        indexed += ix >= 0;
    }
    RULE(indexed == live);
    return live;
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
        RULE(pos >= t->base->nentries && pos < t->next);
        RULE(e != NULL && e->entry.value != DELETED_VALUE);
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

B_str idict_formsQ_broken_rule(B_Hashable wit, B_idict d) {
    broken = NULL;
    hashing = d->hashwit;
    RULE(d->table != NULL || d->numelements == 0);
    if (d->table != NULL && !idict_formsQ_form(wit, d)) {
        RULE(check_table((struct table *)d->table) == d->numelements);
    } else if (d->table != NULL) {
        struct tree *t = (struct tree *)d->table;
        RULE(t->base != NULL && t->base->size > 4);
        if (broken == NULL)
            check_table(t->base);
        RULE(t->at != NULL && t->shift % 5 == 0 && t->next >= t->base->nentries);
        if (broken == NULL)
            RULE(check_at(t, t->at, t->shift, 0) == t->changed);
        RULE(t->changed <= t->base->nentries / 4 + 16);
        int64_t live = 0, new = 0;
        for (int64_t pos = 0; broken == NULL && pos < t->next; pos++) {
            struct changed_entry *e = at_get(t, pos);
            bool in_base = pos < t->base->nentries;
            RULE(e != NULL || in_base);
            if (broken != NULL)
                break;
            struct entry *x = e != NULL ? &e->entry : &entries_of(t->base)[pos];
            if (x->value == DELETED_VALUE)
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
