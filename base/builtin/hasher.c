B_NoneType B_hasherD___init__ (B_hasher self, uint64_t seed) {
    self->_hasher = zig_hash_wyhash_init(seed);
    return B_None;
}

B_NoneType B_hasherD_update (B_hasher self, B_bytes data) {
    act_chunks it;
    actBytesChunks(&it, data);
    const unsigned char *p;
    int64_t n;
    while (actChunkNext(&it, &p, &n))
        zig_hash_wyhash_update(self->_hasher, p, n);
    return B_None;
}

// The one-shot Wyhash of the leaves of value, a str or a bytes, streamed:
// the same value as zig_hash_wyhash_hash_buffer of all the bytes in one run.
// Out of line, so that the cursor is not in the frame of B_hash during the
// dynamic hash call there, which may allocate.
__attribute__((noinline)) uint64_t B_hash_chunks($WORD value, bool is_bytes) {
    act_chunks it;
    if (is_bytes)
        actBytesChunks(&it, (B_bytes)value);
    else
        actStrChunks(&it, (B_str)value);
    _Alignas(16) unsigned char state[256];
    assert(zig_hash_wyhash_size() <= sizeof(state));
    void *h = zig_hash_wyhash_init_in_place(state, 0);
    const unsigned char *p;
    int64_t n;
    while (actChunkNext(&it, &p, &n))
        zig_hash_wyhash_update(h, p, n);
    return zig_hash_wyhash_final(h);
}

uint64_t B_hasherD_finalize (B_hasher self) {
    uint64_t h = zig_hash_wyhash_final(self->_hasher);
    return h;
}

bool B_hasher_bool(B_hasher h) {
    return true;
}

B_str B_hasher_str(B_hasher self) {
    return $FORMAT("<hasher object at %p>", self);
}

B_str B_hasher_repr(B_hasher self) {
    return $FORMAT("<hasher object at %p>",self);
}

B_hasher B_hasherG_new(uint64_t seed) {
    return $NEW(B_hasher, seed);
}

#if defined(__SIZEOF_INT128__) && defined(__BYTE_ORDER__) && __BYTE_ORDER__ == __ORDER_LITTLE_ENDIAN__
// Seed-zero, eight-byte case of the bundled Zig std.hash.Wyhash.
// smallKey uses the swapped 32-bit halves for a and the native word for b.
static inline uint64_t B_wyhash8(uint64_t word) {
    const uint64_t secret0 = UINT64_C(0xa0761d6478bd642f);
    const uint64_t secret1 = UINT64_C(0xe7037ed1a0b428db);
    const __uint128_t seed_product = (__uint128_t)secret0 * secret1;
    const uint64_t seed_state = (uint64_t)seed_product ^ (uint64_t)(seed_product >> 64);
    const uint64_t swapped = (word << 32) | (word >> 32);
    const __uint128_t product = (__uint128_t)(swapped ^ secret1) * (word ^ seed_state);
    const uint64_t lo = (uint64_t)product ^ secret0 ^ UINT64_C(8);
    const uint64_t hi = (uint64_t)(product >> 64) ^ secret1;
    const __uint128_t mixed = (__uint128_t)lo * hi;
    return (uint64_t)mixed ^ (uint64_t)(mixed >> 64);
}
#endif

uint64_t B_hash(B_Hashable wit, $WORD value) {
    // These builtins each hash one contiguous buffer.  Use Wyhash's one-shot
    // operation so these common dict/set paths do not allocate an Acton hasher
    // and its Zig state.  Other Hashable implementations retain the streaming
    // protocol.
#define HASH_SCALAR(type)                                                        \
    if (wit == (B_Hashable)B_HashableD_##type##G_witness) {                     \
        B_##type scalar = (B_##type)value;                                       \
        return zig_hash_wyhash_hash_buffer(                                      \
            0, (const uint8_t *)&scalar->val, sizeof(scalar->val));              \
    }

#if defined(__SIZEOF_INT128__) && defined(__BYTE_ORDER__) && __BYTE_ORDER__ == __ORDER_LITTLE_ENDIAN__
    if (wit == (B_Hashable)B_HashableD_intG_witness)
        return B_wyhash8((uint64_t)((B_int)value)->val);
    if (wit == (B_Hashable)B_HashableD_u64G_witness)
        return B_wyhash8(((B_u64)value)->val);
#else
    HASH_SCALAR(int)
    HASH_SCALAR(u64)
#endif
    if (wit == (B_Hashable)B_HashableD_strG_witness) {
        B_str str_value = (B_str)value;
        if (str_value->bytes != NULL)
            return zig_hash_wyhash_hash_buffer(0, str_value->bytes, str_value->nbytes);
        return B_hash_chunks(value, false);
    }
    if (wit == (B_Hashable)B_HashableD_bytesG_witness) {
        B_bytes bytes_value = (B_bytes)value;
        if (bytes_value->bytes != NULL)
            return zig_hash_wyhash_hash_buffer(0, bytes_value->bytes, bytes_value->nbytes);
        return B_hash_chunks(value, true);
    }
    if (wit == (B_Hashable)B_HashableD_floatG_witness) {
        B_float float_value = (B_float)value;
        // Equal positive and negative zero must hash identically.
        double val = float_value->val == 0.0 ? 0.0 : float_value->val;
        return zig_hash_wyhash_hash_buffer(
            0, (const uint8_t *)&val, sizeof(val));
    }
    if (wit == (B_Hashable)B_HashableD_complexG_witness) {
        B_complex complex_value = (B_complex)value;
        double parts[2];
        B_complex_hash_parts(complex_value->val, parts);
        return zig_hash_wyhash_hash_buffer(
            0, (const uint8_t *)parts, sizeof(parts));
    }
    HASH_SCALAR(bool)
    HASH_SCALAR(i32)
    HASH_SCALAR(i16)
    HASH_SCALAR(i8)
    HASH_SCALAR(u32)
    HASH_SCALAR(u16)
    HASH_SCALAR(u8)
    HASH_SCALAR(u1)

#undef HASH_SCALAR

    // Hashable.hash has a compiler-checked non-escape contract for its hasher
    // parameter.  That makes both the small Acton wrapper and Wyhash's private
    // state valid automatic objects for exactly this dynamic call.  Public
    // hasher(seed) construction uses B_hasherG_new and allocates on the GC
    // heap, because such a hasher may escape its creating function.
    size_t state_size = zig_hash_wyhash_size();
    max_align_t state_storage[(state_size + sizeof(max_align_t) - 1) /
                              sizeof(max_align_t)];
    struct B_hasher h_storage;
    B_hasher h = &h_storage;
    h->$class = &B_hasherG_methods;
    h->_hasher = zig_hash_wyhash_init_in_place(state_storage, 0);
    wit->$class->hash(wit, value, h);
    return B_hasherD_finalize(h);
}

void B_hasherD___serialize__(B_hasher self, $Serial$state state) {
    // TODO
}

B_hasher B_hasherD___deserialize__(B_hasher self, $Serial$state state) {
    // TODO
    return B_hasherG_new(0);
}

// Show/Bool protocol entry points and legacy class-method shims.
B_DEFINE_SHOW(hasher)
B_DEFINE_BOOL(hasher)
