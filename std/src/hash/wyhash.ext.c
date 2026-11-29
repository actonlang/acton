void stdQ_hashQ_wyhashQ___ext_init__() {}

size_t zig_hash_wyhash_size(void);
void *zig_hash_wyhash_init_in_place(void *storage, uint64_t seed);
void zig_hash_wyhash_update(void *hasher, const uint8_t *ptr, size_t len);
uint64_t zig_hash_wyhash_final(void *hasher);
uint64_t zig_hash_wyhash_hash(uint64_t seed, B_bytes data);

// The state holds no pointers, so it is allocated atomic, which also gives it
// the alignment that it needs. The bytearray of the Hasher copies it into
// memory of the same kind.
B_bytes stdQ_hashQ_wyhashQ__new_state (uint64_t seed) {
    size_t size = zig_hash_wyhash_size();
    void *state = acton_malloc_atomic(size);
    if (state == NULL)
        RAISE(B_MemoryError, actStrFromCString("Out of memory in Wyhash"));
    zig_hash_wyhash_init_in_place(state, seed);
    return actBytesFromCStringLength(state, (int64_t)size);
}

B_NoneType stdQ_hashQ_wyhashQ_HasherD_update (stdQ_hashQ_wyhashQ_Hasher self, B_bytes data) {
    zig_hash_wyhash_update(self->_state->str, data->str, data->nbytes);
    return B_None;
}

uint64_t stdQ_hashQ_wyhashQ_HasherD_finalize (stdQ_hashQ_wyhashQ_Hasher self) {
    return zig_hash_wyhash_final(self->_state->str);
}

uint64_t stdQ_hashQ_wyhashQ_hash (uint64_t seed, B_bytes data) {
    uint64_t result = zig_hash_wyhash_hash(seed, data);
    return result;
}
