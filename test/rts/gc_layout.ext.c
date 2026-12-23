#include <stdio.h>
#include <string.h>
#include <unistd.h>
#include "rts/common.h"
#include <gc/gc_mark.h>

void gc_layoutQ___ext_init__(void) {}

static _Noreturn void fail(const char *what) {
    printf("%s\n", what);
    fflush(stdout);
    _exit(1);
}

int64_t gc_layoutQ_kind_of($WORD o) {
    return GC_get_kind_and_size(o, NULL);
}

// The poisoned words, their old values and the links to the new objects, in
// C library memory, which the collector does not scan
#define MAX_POISONED 65536
struct poisoned {
    void **word;
    void *old;
    void *link;
};
static struct poisoned *poisoned;
static int64_t n_poisoned;

static void poison_word(void **word) {
    if (poisoned == NULL && (poisoned = calloc(MAX_POISONED, sizeof(*poisoned))) == NULL)
        fail("no memory for the poisoned words");
    if (n_poisoned == MAX_POISONED)
        fail("too many poisoned words");
    struct poisoned *p = &poisoned[n_poisoned++];
    void *young = GC_malloc_atomic(64);
    p->word = word;
    p->old = *word;
    p->link = young;
    if (GC_general_register_disappearing_link(&p->link, young) != GC_SUCCESS)
        fail("no disappearing link");
    *word = young;
}

// Poisons the words from word first to the end of the memory of o that the
// bitmap descriptor of its class does not name, or the given words
static int64_t poison_from(B_value o, size_t first, B_list words) {
    GC_word d = o->$class->$GCdescr;
    size_t nwords = GC_size(o) / sizeof(void *);
    int64_t n = 0;
    if ((d & GC_DS_TAGS) != GC_DS_BITMAP) {
        if (words == NULL)
            fail("a descriptor that is not a bitmap, and no words");
        for (int64_t i = 0; i < words->length; i++) {
            int64_t w = fromB_int((B_int)words->data[i]);
            if (w < 1 || (size_t)w >= nwords)
                fail("a word outside the object");
            poison_word(&((void **)o)[w]);
            n++;
        }
        return n;
    }
    for (size_t w = first; w < nwords; w++) {
        // The most significant bit of a bitmap descriptor is word 0
        if (w < 62 && ((d >> (63 - w)) & 1))
            continue;
        poison_word(&((void **)o)[w]);
        n++;
    }
    return n;
}

int64_t gc_layoutQ_poison($WORD o, B_list words) {
    return poison_from((B_value)o, 1, words);
}

int64_t gc_layoutQ_poison_actor($WORD a) {
    return poison_from((B_value)a, sizeof(struct B_Actor) / sizeof(void *), NULL);
}

int64_t gc_layoutQ_unpoison(void) {
    int64_t alive = 0;
    for (int64_t i = 0; i < n_poisoned; i++) {
        struct poisoned *p = &poisoned[i];
        *p->word = p->old;
        if (p->link != NULL) {
            GC_unregister_disappearing_link(&p->link);
            alive++;
        }
    }
    n_poisoned = 0;
    return alive;
}

// The objects of tracked_new, with their links in C library memory
#define MAX_TRACKED 1024
static void **tracked;
static int64_t n_tracked;

void *gc_layoutQ_tracked_new(int64_t n) {
    if (tracked == NULL && (tracked = calloc(MAX_TRACKED, sizeof(void *))) == NULL)
        fail("no memory for the tracked objects");
    if (n_tracked == MAX_TRACKED)
        fail("too many tracked objects");
    int64_t *obj = GC_malloc(64);
    obj[0] = n;
    tracked[n_tracked] = obj;
    if (GC_general_register_disappearing_link(&tracked[n_tracked], obj) != GC_SUCCESS)
        fail("no disappearing link");
    n_tracked++;
    return obj;
}

int64_t gc_layoutQ_tracked_value(void *p) {
    for (int64_t i = 0; i < n_tracked; i++)
        if (tracked[i] == p)
            return ((int64_t *)p)[0];
    return -1;
}

// Zeroes 64 KiB of stack below the frame of the caller, where calls that
// returned left their locals, and on return the caller-saved registers
__attribute__((noinline, zero_call_used_regs("all-gpr")))
static void clear_dead_stack(void) {
    char area[64 * 1024];
    memset(area, 0, sizeof(area));
    // Nothing reads the area, so tell the compiler that something might
    __asm__ __volatile__("" : : "r"(area) : "memory");
}

B_NoneType gc_layoutQ_collect(void) {
    clear_dead_stack();
    GC_gcollect();
    GC_gcollect();
    return B_None;
}

$WORD gc_layoutQ_round_trip_alloc($WORD value) {
    $ROW row = $serialize(($Serializable)value, NULL);
    $SerializableG_class methods = (($Serializable)value)->$class;
    $WORD restored = methods->__deserialize__(NULL, NULL);
    struct $Serial$state state = {
        .row = row->next, .row_no = 1, .globmap = NULL,
        .done = $NEW(B_dict, (B_Hashable)B_HashableD_intG_witness, NULL, NULL)
    };
    B_dictD_setitem(state.done, toB_int(0), restored);
    return methods->__deserialize__(restored, &state);
}

// The start of the objects of base/builtin/hash_tree.zig, which differs for an
// idict and an iset
struct idict_changes {
    void *class;
    int64_t zero;
    void *base;
    void **at;
};

struct iset_changes {
    void *class;
    struct $TableG_class **base;
    void **at;
};

B_value gc_layoutQ_changes_of(B_idict d) {
    struct idict_changes *t = (struct idict_changes *)d->table;
    if (t->zero != 0)
        fail("an idict without changes");
    return (B_value)t;
}

B_value gc_layoutQ_replaced_entry_of(B_idict d) {
    return (B_value)((struct idict_changes *)gc_layoutQ_changes_of(d))->at[0];
}

B_value gc_layoutQ_set_changes_of(B_iset s) {
    if (s->mask != 0)
        fail("an iset without changes");
    return s->table;
}

B_value gc_layoutQ_added_entry_of(B_iset s) {
    // The position of the entry is the first after those of the table, which
    // the class of the table counts. at has two levels.
    struct iset_changes *t = (struct iset_changes *)gc_layoutQ_set_changes_of(s);
    uint64_t pos = (*t->base)->size;
    return (B_value)((void **)t->at[pos >> 5])[pos & 31];
}
