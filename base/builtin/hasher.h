struct B_hasher;
typedef struct B_hasher *B_hasher;

/*
struct B_hasherG_class {
    char *$name;
    GC_word $GCdescr;
    int $class_id;
    $SuperG_class $superclass;
    B_NoneType (*__init__) (B_hasher, u64);
    void (*__serialize__) (B_hasher, $Serial$state);
    B_hasher (*__deserialize__) (B_hasher, $Serial$state);
    B_NoneType (*update) (B_hasher, B_bytes);
    B_u64 (*finalize) (B_hasher);
};
*/

struct B_hasher {
    struct B_hasherG_class *$class;
    void  *_hasher;
};
#define B_hasherG_GCFIELDS(F, X) F(struct B_hasher, _hasher, X)
ACTON_GC_CHECK_FIELDS(struct B_hasher, B_hasherG_GCFIELDS, 1);

extern struct B_hasherG_class B_hasherG_methods;
B_hasher B_hasherG_new(uint64_t);

void *zig_hash_wyhash_init(uint64_t seed);
size_t zig_hash_wyhash_size(void);
void *zig_hash_wyhash_init_in_place(void *storage, uint64_t seed);
void zig_hash_wyhash_update(void *hasher, const uint8_t *ptr, size_t len);
uint64_t zig_hash_wyhash_total_len(void *hasher);
uint64_t zig_hash_wyhash_final(void *hasher);
uint64_t zig_hash_wyhash_hash_buffer(uint64_t seed, const uint8_t *ptr, size_t len);

uint64_t zig_hash_wyhash_hash(uint64_t seed, B_bytes data);

// The Wyhash, seed 0, of the leaves that a chunk cursor walks
struct act_chunks;
uint64_t B_hash_chunks(struct act_chunks *it);

// Witness-free formatting and truth workers.
bool B_hasher_bool(B_hasher self);
B_str B_hasher_str(B_hasher self);
B_str B_hasher_repr(B_hasher self);
