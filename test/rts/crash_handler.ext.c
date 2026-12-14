#define GC_THREADS 1
#include <gc.h>

void crash_handlerQ___ext_init__() {
}

// The store through this pointer faults. The pointer is volatile so that the
// compiler cannot see that it is NULL, and the function is exempt from the
// sanitizer so that the store reaches the memory, instead of a trap.
static int *volatile null_pointer = NULL;

__attribute__((no_sanitize("undefined")))
static void *store_through_null(void *arg) {
    *null_pointer = 1;
    return NULL;
}

B_NoneType crash_handlerQ_write_null() {
    store_through_null(NULL);
    return B_None;
}

B_NoneType crash_handlerQ_write_null_holding_gc_lock() {
    GC_call_with_alloc_lock(store_through_null, NULL);
    return B_None;
}
