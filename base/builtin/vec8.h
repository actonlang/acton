#pragma once

struct B_vec8 {
    struct B_vec8G_class *$class;
    acton_vec8 val;
};

B_vec8 toB_vec8(acton_vec8 value);
void B_vec8_serialize_raw(acton_vec8 value, $Serial$state state);
acton_vec8 B_vec8_deserialize_raw($Serial$state state);

static inline __attribute__((always_inline)) bool B_vec8_any_le(acton_vec8 a, double bound) {
    return __builtin_reduce_or(a <= bound) != 0;
}

static inline __attribute__((always_inline)) int64_t B_vec8_mask_le(acton_vec8 a, double bound) {
    const acton_vec8_mask weights = {128, 64, 32, 16, 8, 4, 2, 1};
    return __builtin_reduce_or((a <= bound) & weights);
}
