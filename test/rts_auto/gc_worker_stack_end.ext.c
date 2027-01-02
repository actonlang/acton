#include <pthread.h>
#include "rts/common.h"

void gc_worker_stack_endQ___ext_init__(void) {}

#ifdef __GLIBC__
// pthread.h declares it only with _GNU_SOURCE, which the generated .native.c
// that includes this one does not define
int pthread_getattr_np(pthread_t thread, pthread_attr_t *attr);

// The address where the mapping of this thread's stack ends, inverted, so that
// the search does not count a copy that this function or its caller leaves on
// the stack
__attribute__((noinline))
static uintptr_t inverted_stack_end(void) {
    pthread_attr_t attr;
    void *start;
    size_t size;
    if (pthread_getattr_np(pthread_self(), &attr) != 0
        || pthread_attr_getstack(&attr, &start, &size) != 0)
        abort();
    pthread_attr_destroy(&attr);
    return ~((uintptr_t)start + size);
}
#endif

int64_t gc_worker_stack_endQ_stack_end_words(void) {
    int64_t words = 0;
#ifdef __GLIBC__
    uintptr_t inverted = inverted_stack_end();
    struct GC_stack_base base;
    GC_get_my_stackbottom(&base);
    volatile uintptr_t *end = base.mem_base;
    for (volatile uintptr_t *p = __builtin_frame_address(0); p < end; p++) {
        if (~*p == inverted)
            words++;
    }
#endif
    return words;
}
