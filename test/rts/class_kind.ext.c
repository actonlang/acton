#include <inttypes.h>
#include <stdatomic.h>
#include <stdio.h>
#include <string.h>
#include <unistd.h>
#include "rts/common.h"
#include <gc/gc_mark.h>

void class_kindQ___ext_init__(void) {}

int64_t class_kindQ_message_kind(B_Msg m) {
    return GC_get_kind_and_size(m, NULL);
}

int64_t class_kindQ_construction_kind(void) {
    void *ctx = GET_WCTX()->construction;
    return ctx != NULL ? GC_get_kind_and_size(ctx, NULL) : -1;
}

bool class_kindQ_construction_described(void) {
    struct ConstructionContext *ctx = GET_WCTX()->construction;
    return ctx != NULL && ctx->$class->$GCdescr != 0;
}

// The words that hold the watched objects
enum { NEXT, CONT, TO, WAITING, VALUE, MESSAGES, STARTUPS, ACTORS, FAILED, N_WORDS };
static const char *word_names[N_WORDS] = {
    "$next of B_Msg", "$cont of B_Msg", "$to of B_Msg", "$waiting of B_Msg",
    "value of B_Msg", "messages of ConstructionContext",
    "startups of ConstructionContext", "actors of ConstructionContext",
    "failed of ConstructionContext",
};

static _Noreturn void fail(void) {
    fflush(stdout);
    _exit(1);
}

// The links are in C library memory, which the collector does not scan
#define N_LINKS 8192
static void **links;
static int words[N_LINKS];
static int64_t n_links;

static void watch(void *obj, int word) {
    if (links == NULL && (links = calloc(N_LINKS, sizeof(void *))) == NULL) {
        printf("no memory for the links\n");
        fail();
    }
    if (n_links == N_LINKS) {
        printf("more than %d watched objects\n", N_LINKS);
        fail();
    }
    links[n_links] = obj;
    words[n_links] = word;
    if (GC_general_register_disappearing_link(&links[n_links], obj) != GC_SUCCESS) {
        printf("no disappearing link to %p\n", obj);
        fail();
    }
    n_links++;
}

B_NoneType class_kindQ_watch_message(B_Msg m) {
    watch(m, NEXT);
    watch(m->$cont, CONT);
    return B_None;
}

B_NoneType class_kindQ_watch_result(B_Msg m) {
    watch(m->value, VALUE);
    watch(m->$to, TO);
    return B_None;
}

B_NoneType class_kindQ_watch_waiter(class_kindQ_Waiter w) {
    watch(w, WAITING);
    return B_None;
}

int64_t class_kindQ_watch_construction(void) {
    struct ConstructionContext *ctx = GET_WCTX()->construction;
    int64_t n = n_links;
    for (B_Msg m = ctx->messages; m != NULL; m = m->$next)
        watch(m, MESSAGES);
    for (B_Msg m = ctx->startups; m != NULL; m = m->$next)
        watch(m, STARTUPS);
    for (struct ConstructionActor *e = ctx->actors; e != NULL; e = e->next)
        watch(e, ACTORS);
    if (ctx->failed != NULL)
        watch(ctx->failed, FAILED);
    return n_links - n;
}

// Zeroes 64 KiB of stack below the frame of the caller, where calls that
// returned left their locals, and on return the caller-saved registers,
// as clear_before_poll in base/rts/rts.c does before a worker waits
__attribute__((noinline, zero_call_used_regs("all-gpr")))
static void clear_dead_stack(void) {
    char area[64 * 1024];
    memset(area, 0, sizeof(area));
    // Nothing reads the area, so tell the compiler that something might
    __asm__ __volatile__("" : : "r"(area) : "memory");
}

B_NoneType class_kindQ_collect(void) {
    clear_dead_stack();
    GC_gcollect();
    GC_gcollect();
    return B_None;
}

int64_t class_kindQ_check_kept(bool drop) {
    int64_t watched[N_WORDS] = {0}, lost[N_WORDS] = {0}, n = n_links;
    bool any = false;
    for (int64_t i = 0; i < n; i++) {
        watched[words[i]]++;
        if (links[i] == NULL) {
            lost[words[i]]++;
            any = true;
        }
    }
    if (any) {
        for (int w = 0; w < N_WORDS; w++)
            if (lost[w] > 0)
                printf("a collection reclaimed %" PRId64 " of %" PRId64 " objects held by %s\n",
                       lost[w], watched[w], word_names[w]);
        fail();
    }
    if (drop) {
        for (int64_t i = 0; i < n; i++)
            GC_unregister_disappearing_link(&links[i]);
        n_links = 0;
    }
    return n;
}

// The messages behind the first in the mailbox of actor a, with waiting
// those that an actor waits for
static int64_t behind(B_Actor a, bool waiting) {
    int64_t n = 0;
    while (atomic_exchange(&a->B_Msg_lock, 1))
        ;
    for (B_Msg m = a->B_Msg->$next; m != NULL; m = m->$next)
        n += !waiting || m->$waiting != NULL;
    atomic_store(&a->B_Msg_lock, 0);
    return n;
}

int64_t class_kindQ_wait_mailbox(int64_t n, bool waiting) {
    B_Actor self = GET_SELF();
    for (int i = 0; i < 60000; i++) {
        if (behind(self, waiting) >= n)
            return n;
        usleep(1000);
    }
    printf("%" PRId64 " of %" PRId64 " messages in the mailbox after "
           "60000 sleeps of 1 ms\n", behind(self, waiting), n);
    fail();
}
