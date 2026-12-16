// SHA-256 itself comes from Zig's std.crypto, see base/__root.zig. This file
// allocates the state of a Hasher and the digests.

size_t zig_crypto_hash_sha256_size(void);
void zig_crypto_hash_sha256_init(void *storage);
void zig_crypto_hash_sha256_update(void *hasher, const unsigned char *data, size_t len);
void zig_crypto_hash_sha256_finalize(const void *hasher, unsigned char *out);
void zig_crypto_hash_sha256_hash(const unsigned char *data, size_t len, unsigned char *out);

#define SHA256_DIGEST_SIZE 32

void stdQ_cryptoQ_hashQ_sha256Q___ext_init__() {}

// The data of a new bytes value is aligned as the collector aligns an
// object, to 16 bytes, which the state of a hasher needs.
B_bytes stdQ_cryptoQ_hashQ_sha256Q__new_state () {
    B_bytes state = actBytesUnfilled((int64_t)zig_crypto_hash_sha256_size());
    zig_crypto_hash_sha256_init(state->str);
    return state;
}

B_NoneType stdQ_cryptoQ_hashQ_sha256Q_HasherD_update (stdQ_cryptoQ_hashQ_sha256Q_Hasher self, B_bytes data) {
    zig_crypto_hash_sha256_update(self->_state->str, data->str, (size_t)data->nbytes);
    return B_None;
}

B_bytes stdQ_cryptoQ_hashQ_sha256Q_HasherD_finalize (stdQ_cryptoQ_hashQ_sha256Q_Hasher self) {
    B_bytes digest = actBytesUnfilled(SHA256_DIGEST_SIZE);
    zig_crypto_hash_sha256_finalize(self->_state->str, digest->str);
    return digest;
}

B_bytes stdQ_cryptoQ_hashQ_sha256Q_hash (B_bytes data) {
    B_bytes digest = actBytesUnfilled(SHA256_DIGEST_SIZE);
    zig_crypto_hash_sha256_hash(data->str, (size_t)data->nbytes, digest->str);
    return digest;
}
