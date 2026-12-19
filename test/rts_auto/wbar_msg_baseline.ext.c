#include "rts/common.h"

// The links are in C library memory, which the collector does not scan
static void **links;
static int64_t n_links;

void wbar_msg_baselineQ___ext_init__(void) {}

B_NoneType wbar_msg_baselineQ_poison(B_Msg m) {
    if (links == NULL)
        links = calloc(4096, sizeof(void *));
    assert(links != NULL && n_links < 4096);
    void *young = GC_malloc_atomic(64);
    links[n_links] = young;
    GC_general_register_disappearing_link(&links[n_links], young);
    n_links++;
    m->$baseline = (time_t)(uintptr_t)young;
    return B_None;
}

int64_t wbar_msg_baselineQ_poisoned_alive(void) {
    int64_t alive = 0;
    for (int64_t i = 0; i < n_links; i++)
        alive += links[i] != NULL;
    return alive;
}
