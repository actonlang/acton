// SHA-256 itself comes from Zig's std.crypto, see base/__root.zig. This file
// allocates the state of a Hasher and the digests.

size_t zig_crypto_hash_sha256_size(void);
void zig_crypto_hash_sha256_init(void *storage);
void zig_crypto_hash_sha256_update(void *hasher, const unsigned char *data, size_t len);
void zig_crypto_hash_sha256_finalize(const void *hasher, unsigned char *out);
void zig_crypto_hash_sha256_hash(const unsigned char *data, size_t len, unsigned char *out);

#define SHA256_DIGEST_SIZE 32

void stdQ_cryptoQ_hashQ_sha256Q___ext_init__() {}

// The state of a hasher and a digest hold no pointers, so they are allocated
// atomic, which also gives the state its alignment of 16 bytes.
static void *sha256_alloc(size_t size) {
    void *buf = acton_malloc_atomic(size);
    if (buf == NULL)
        RAISE(B_MemoryError, actStrFromCString("Out of memory in SHA-256"));
    return buf;
}

B_bytes stdQ_cryptoQ_hashQ_sha256Q__new_state () {
    size_t size = zig_crypto_hash_sha256_size();
    void *state = sha256_alloc(size);
    zig_crypto_hash_sha256_init(state);
    return actBytesFromCStringLength(state, (int64_t)size);
}

B_NoneType stdQ_cryptoQ_hashQ_sha256Q_HasherD_update (stdQ_cryptoQ_hashQ_sha256Q_Hasher self, B_bytes data) {
    zig_crypto_hash_sha256_update(self->_state->str, data->str, (size_t)data->nbytes);
    return B_None;
}

B_bytes stdQ_cryptoQ_hashQ_sha256Q_HasherD_finalize (stdQ_cryptoQ_hashQ_sha256Q_Hasher self) {
    unsigned char *digest = sha256_alloc(SHA256_DIGEST_SIZE);
    zig_crypto_hash_sha256_finalize(self->_state->str, digest);
    return actBytesFromCStringLength((const char *)digest, SHA256_DIGEST_SIZE);
}

B_bytes stdQ_cryptoQ_hashQ_sha256Q_hash (B_bytes data) {
    unsigned char *digest = sha256_alloc(SHA256_DIGEST_SIZE);
    zig_crypto_hash_sha256_hash(data->str, (size_t)data->nbytes, digest);
    return actBytesFromCStringLength((const char *)digest, SHA256_DIGEST_SIZE);
}
