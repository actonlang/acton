#pragma once
#include <stdint.h>

// Fixed-width local value. The alignment also permits storage in GC objects.
typedef double acton_vec8 __attribute__((vector_size(64), aligned(8)));
typedef int64_t acton_vec8_mask __attribute__((vector_size(64)));

static inline acton_vec8 B_vec8_make(double a0, double a1, double a2, double a3,
                                    double a4, double a5, double a6, double a7) {
    return (acton_vec8){a0, a1, a2, a3, a4, a5, a6, a7};
}

static inline __attribute__((always_inline))
acton_vec8 B_vec8_add(acton_vec8 a, acton_vec8 b) {
#pragma clang fp contract(off) reassociate(off)
    return a + b;
}

static inline __attribute__((always_inline))
acton_vec8 B_vec8_sub(acton_vec8 a, acton_vec8 b) {
#pragma clang fp contract(off) reassociate(off)
    return a - b;
}

static inline __attribute__((always_inline))
acton_vec8 B_vec8_mul(acton_vec8 a, acton_vec8 b) {
#pragma clang fp contract(off) reassociate(off)
    return a * b;
}

static inline __attribute__((always_inline))
acton_vec8 B_vec8_div(acton_vec8 a, acton_vec8 b) {
#pragma clang fp contract(off) reassociate(off)
    return a / b;
}
