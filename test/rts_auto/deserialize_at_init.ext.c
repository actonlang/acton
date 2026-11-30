#include "rts/common.h"

#define N_LISTS 100

// The links are in C library memory, which the collector does not scan
static void **links;
static bool watched[2 * N_LISTS];

void deserialize_at_initQ___ext_init__(void) {}

B_list deserialize_at_initQ_watch(B_list lists) {
    assert(lists->length == N_LISTS);
    links = calloc(2 * N_LISTS, sizeof(void *));
    assert(links != NULL);
    for (int64_t i = 0; i < 2 * N_LISTS; i++) {
        void *p = ((B_list)lists->data[i / 2])->data[i % 2];
        if (GC_base(p) == p) {
            links[i] = p;
            GC_general_register_disappearing_link(&links[i], p);
            watched[i] = true;
        }
    }
    return lists;
}

int64_t deserialize_at_initQ_check(B_list lists) {
    int64_t lost = 0, wrong = 0;
    for (int64_t i = 0; i < 2 * N_LISTS; i++)
        lost += watched[i] && links[i] == NULL;
    for (int64_t i = 0; i < N_LISTS; i++) {
        B_list l = (B_list)lists->data[i];
        B_Msg m = (B_Msg)l->data[0];
        B_Actor a = (B_Actor)l->data[1];
        wrong += m->$class != &B_MsgG_methods || m->value == NULL
                 || ((B_int)m->value)->val != 4242;
        wrong += a->$class != &B_ActorG_methods || a->$consume_hd != 4243;
    }
    if (lost > 0 || wrong > 0) {
        printf("%" PRId64 " objects reclaimed and %" PRId64
               " that do not hold what was restored\n", lost, wrong);
        return 1;
    }
    return 0;
}
