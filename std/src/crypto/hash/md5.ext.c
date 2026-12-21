// MD5 itself comes from Zig's std.crypto, see base/__root.zig. This file
// allocates the state of a Hasher and the digest.

size_t zig_crypto_hash_md5_size(void);
void zig_crypto_hash_md5_init(void *storage);
void zig_crypto_hash_md5_update(void *hasher, B_bytes data);
void zig_crypto_hash_md5_finalize(void *hasher, unsigned char *out);

#define MD5_DIGEST_SIZE 16

void stdQ_cryptoQ_hashQ_md5Q___ext_init__() {}

// The data of a new bytes value is aligned as the collector aligns an
// object, which the state of a hasher needs.
B_bytes stdQ_cryptoQ_hashQ_md5Q__new_state () {
    B_bytes state = actBytesUnfilled((int64_t)zig_crypto_hash_md5_size());
    zig_crypto_hash_md5_init(state->bytes);
    return state;
}

B_NoneType stdQ_cryptoQ_hashQ_md5Q_HasherD_update (stdQ_cryptoQ_hashQ_md5Q_Hasher self, B_bytes data) {
    zig_crypto_hash_md5_update(self->_state->str, data);
    return B_None;
}

B_bytes stdQ_cryptoQ_hashQ_md5Q_HasherD_finalize (stdQ_cryptoQ_hashQ_md5Q_Hasher self) {
    B_bytes digest = actBytesUnfilled(MD5_DIGEST_SIZE);
    zig_crypto_hash_md5_finalize(self->_state->str, digest->bytes);
    return digest;
}
