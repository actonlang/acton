#include <pthread.h>
#include "rts/common.h"

// The links are in C library memory, which the collector does not scan
#define MAX_LINKS (1 << 19)
static void **links;
static int64_t n_links;
static pthread_mutex_t links_lock = PTHREAD_MUTEX_INITIALIZER;
static _Atomic int64_t counters[3];

void cleanup_refillQ___ext_init__(void) {}

int64_t cleanup_refillQ_track_long($WORD o) {
    pthread_mutex_lock(&links_lock);
    if (links == NULL)
        links = calloc(MAX_LINKS, sizeof(void *));
    if (links == NULL || n_links == MAX_LINKS)
        abort();
    int64_t i = n_links++;
    links[i] = o;
    if (GC_register_long_link(&links[i], o) != GC_SUCCESS)
        abort();
    pthread_mutex_unlock(&links_lock);
    return i;
}

int64_t cleanup_refillQ_check_long(int64_t i, $WORD o) {
    if (links[i] == NULL)
        return 1;
    return links[i] == o ? 0 : 2;
}

B_NoneType cleanup_refillQ_bump(int64_t i) {
    counters[i] += 1;
    return B_None;
}

int64_t cleanup_refillQ_counter(int64_t i) {
    return counters[i];
}
