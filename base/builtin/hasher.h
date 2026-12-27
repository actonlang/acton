// The hasher class, which hasher.zig defines, with B_hash. Its class struct
// and the declarations of B_hash and of most of its methods are in the
// generated __builtin__.h.

struct B_hasher;
typedef struct B_hasher *B_hasher;

struct B_hasher {
    struct B_hasherG_class *$class;
    void  *_hasher;
};
#define B_hasherG_GCFIELDS(F, X) F(struct B_hasher, _hasher, X)
ACTON_GC_CHECK_FIELDS(struct B_hasher, B_hasherG_GCFIELDS, 1);

extern struct B_hasherG_class B_hasherG_methods;
B_hasher B_hasherG_new(uint64_t);
// The generated __builtin__.closures.inc puts these in the class struct
void B_hasherD___serialize__(B_hasher, $Serial$state);
B_hasher B_hasherD___deserialize__(B_hasher, $Serial$state);

size_t zig_hash_wyhash_size(void);
void *zig_hash_wyhash_init_in_place(void *storage, uint64_t seed);
void zig_hash_wyhash_update(void *hasher, const uint8_t *ptr, size_t len);
uint64_t zig_hash_wyhash_final(void *hasher);
uint64_t zig_hash_wyhash_hash_buffer(uint64_t seed, const uint8_t *ptr, size_t len);

uint64_t zig_hash_wyhash_hash(uint64_t seed, B_bytes data);

// Witness-free formatting and truth workers.
bool B_hasher_bool(B_hasher self);
B_str B_hasher_str(B_hasher self);
B_str B_hasher_repr(B_hasher self);
