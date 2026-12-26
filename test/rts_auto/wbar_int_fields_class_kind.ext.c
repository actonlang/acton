#include <assert.h>
#include <gc/gc_mark.h>
#include "rts/common.h"

// The links are in C library memory, which the collector does not scan
#define MAX_LINKS 32768
static void **links;
static int64_t n_links;

void wbar_int_fields_class_kindQ___ext_init__(void) {}

int64_t wbar_int_fields_class_kindQ_kind_of($WORD o) {
    return GC_get_kind_and_size(o, NULL);
}

// Poisons the words from word first to the end of the memory of o that the
// bitmap descriptor of its class does not name. For an object of a count
// kind these are the words that the descriptor of the kind does not name.
static int64_t poison_from(B_value o, size_t first) {
    GC_word d = o->$class->$GCdescr;
    assert((d & GC_DS_TAGS) == GC_DS_BITMAP);
    size_t nwords = GC_size(o) / sizeof(void *);
    if (links == NULL)
        links = calloc(MAX_LINKS, sizeof(void *));
    assert(links != NULL);
    int64_t n = 0;
    for (size_t w = first; w < nwords; w++) {
        // The most significant bit of a bitmap descriptor is word 0
        if (w < 62 && ((d >> (63 - w)) & 1))
            continue;
        assert(n_links < MAX_LINKS);
        void *young = GC_malloc_atomic(64);
        links[n_links] = young;
        GC_general_register_disappearing_link(&links[n_links], young);
        n_links++;
        ((void **)o)[w] = young;
        n++;
    }
    return n;
}

int64_t wbar_int_fields_class_kindQ_poison($WORD o) {
    return poison_from((B_value)o, 1);
}

int64_t wbar_int_fields_class_kindQ_poison_actor($WORD a) {
    return poison_from((B_value)a, sizeof(struct B_Actor) / sizeof(void *));
}

int64_t wbar_int_fields_class_kindQ_poisoned_alive(void) {
    int64_t alive = 0;
    for (int64_t i = 0; i < n_links; i++)
        alive += links[i] != NULL;
    return alive;
}
