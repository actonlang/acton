// MD5 itself comes from Zig's std.crypto, see base/__root.zig. This file
// allocates the state of a Hasher and the digest.

size_t zig_crypto_hash_md5_size(void);
void zig_crypto_hash_md5_init(void *storage);
void zig_crypto_hash_md5_update(void *hasher, B_bytes data);
void zig_crypto_hash_md5_finalize(void *hasher, unsigned char *out);

#define MD5_DIGEST_SIZE 16

void stdQ_cryptoQ_hashQ_md5Q___ext_init__() {}

// The state of a hasher and a digest hold no pointers, so they are allocated
// atomic, which also gives the state its alignment.
static void *md5_alloc(size_t size) {
    void *buf = acton_malloc_atomic(size);
    if (buf == NULL)
        RAISE(B_MemoryError, actStrFromCString("Out of memory in MD5"));
    return buf;
}

B_bytes stdQ_cryptoQ_hashQ_md5Q__new_state () {
    size_t size = zig_crypto_hash_md5_size();
    void *state = md5_alloc(size);
    zig_crypto_hash_md5_init(state);
    return actBytesFromCStringLength(state, (int64_t)size);
}

B_NoneType stdQ_cryptoQ_hashQ_md5Q_HasherD_update (stdQ_cryptoQ_hashQ_md5Q_Hasher self, B_bytes data) {
    zig_crypto_hash_md5_update(self->_state->str, data);
    return B_None;
}

B_bytes stdQ_cryptoQ_hashQ_md5Q_HasherD_finalize (stdQ_cryptoQ_hashQ_md5Q_Hasher self) {
    unsigned char *digest = md5_alloc(MD5_DIGEST_SIZE);
    zig_crypto_hash_md5_finalize(self->_state->str, digest);
    return actBytesFromCStringLength((const char *)digest, MD5_DIGEST_SIZE);
}
