#include <stdlib.h>

void type_test_aliasingQ___ext_init__(void) {
}

static B_int fresh_box(int64_t value) {
    B_int boxed = malloc(sizeof(*boxed));
    boxed->$class = &B_intG_methods;
    boxed->val = value;
    return boxed;
}

// A class test that writes a box as B_int, reads its class through $Super and
// evaluates the box expression twice. With strict aliasing, clang -O3 drops the
// stores to the second box before the read, so an optimized build fails this
// test unless it compiles C with -fno-strict-aliasing. The test keeps
// allocation, initialization and read in one file, so it needs no LTO.
#define FRESH_IS_INT(x) ((x) == B_None ? false : ({ \
    $SuperG_class c = (($Super)(x))->$class; \
    while (c && c != ($SuperG_class)&B_intG_methods) c = c->$superclass; \
    c != 0; }))

bool type_test_aliasingQ_fresh_box_is_int(int64_t n) {
    return FRESH_IS_INT(fresh_box(n));
}
