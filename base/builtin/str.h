struct B_strG_class;

// The longest str, bytes or bytearray, in bytes. It is far more than any
// machine has memory for, and small enough that up to 8 lengths of at most
// this much add up without overflowing an int64_t.
#define MAX_STR_LEN (INT64_MAX / 8)

// A flat str is a block, one object of its header and the bytes right
// behind it, or a header whose bytes lie elsewhere: a view of a block, or
// bytes in permanent storage. Only the latter has base, which holds the
// block or is NULL for permanent storage; a block's header ends before it.
// A str whose bytes field is NULL is a node, struct B_strN. C code reads
// the bytes through the accessors below, which handle both. A block and a
// borrowed header are of the pointer-free kind, which the collector does
// not scan, and a view and a node of the class kind, which it marks by base
// and by the children (str_describe).
struct B_str {
    struct B_strG_class *$class;
    int64_t nbytes;          // length of str in bytes
    int64_t nchars;          // length of str in Unicode chars
    unsigned char *bytes;    // nbytes bytes of UTF-8, not NUL-terminated;
                             // NULL in a node
    B_str base;              // the block that bytes lie in, or NULL
};

// A str node, made by concatenation: it holds two strs, its children, in
// place of bytes. Its children are not empty, and its lengths and depth
// follow from theirs.
typedef struct B_strN *B_strN;
struct B_strN {
    struct B_strG_class *$class;
    int64_t nbytes;          // left->nbytes + right->nbytes
    int64_t nchars;          // left->nchars + right->nchars
    unsigned char *bytes;    // NULL
    B_str left;
    B_str right;
    int64_t depth;           // 1 + the larger depth of the children
};
#define B_strG_GCFIELDS(F, X)  \
    F(struct B_str, nbytes, X) \
    F(struct B_str, nchars, X) \
    F(struct B_str, bytes, X)  \
    F(struct B_str, base, X)
ACTON_GC_CHECK_FIELDS(struct B_str, B_strG_GCFIELDS, 1);

// Decode UTF-8, raising ValueError for invalid input. The Length variants
// take a byte count and keep NUL bytes. Without Copy, the result borrows the
// input, which must be permanent storage that is never freed or changed,
// such as a string literal or a static table: other values made from the
// result can share it. Copy accepts any other input, collector memory
// included.
// Empty strings and one-byte ASCII strings may reuse immutable singletons.
B_str actStrFromCString(const char *str);
B_str actStrFromCStringCopy(const char *str);
B_str actStrFromCStringLength(const char *str, int64_t nbytes);
B_str actStrFromCStringLengthCopy(const char *str, int64_t nbytes);

// A new str of nchars chars in nbytes bytes, whose bytes the caller writes,
// as valid UTF-8, before anything else uses the value.
B_str actStrUnfilled(int64_t nchars, int64_t nbytes);

// A NUL-terminated copy of s, for a C API that takes a C string. Such an API
// takes a NUL as the end of the string, so if s contains one this raises
// nul_error instead, or returns NULL when nul_error is NULL, for a caller that
// reports the error in another way.
const char *actStrToCString(B_str s, B_ValueError nul_error);

B_str $FORMAT(const char *format, ...);

// Format for the % operator and interpolated strings: the format is nbytes long
// and %s, %r and %a take a B_str, so NUL bytes survive (see str.c).
B_str $FORMAT_len(const char *format, int64_t nbytes, ...);

// Find byte position in text from char position.
// Assume i is a valid char index in text
int64_t $byte_no(B_str text, int64_t i);

// Find char position in text from byte position.
// Assume that i is first byte of a char in text.
int64_t $char_no(B_str text, int64_t i);

// Iterators over str's ///////////////////////////////////////////////////////

typedef struct B_IteratorD_str *B_IteratorD_str; ;

struct B_IteratorD_strG_class {
    char *$name;
    GC_word $GCdescr;
    int $class_id;
    $SuperG_class $superclass;
    B_NoneType (*__init__)(B_IteratorD_str, B_str);
    void (*__serialize__)(B_IteratorD_str,$Serial$state);
    B_IteratorD_str (*__deserialize__)(B_IteratorD_str,$Serial$state);
    bool (*__next__)(B_IteratorD_str, $WORD *);
};

// nxt is the offset of the next char in src. The leaf of src that ends at
// offset leaf_end, a flat src being its own leaf, holds the byte at offset i
// at address base + i: base is the address of the leaf's bytes less the
// offset of the leaf in src. base is an integer, not traced, as src holds
// the leaf. leaf_end is 0 until the first char is read.
struct B_IteratorD_str {
    struct B_IteratorD_strG_class *$class;
    B_str src;
    int64_t nxt;
    int64_t leaf_end;
    uintptr_t base;
};
#define B_IteratorD_strG_GCFIELDS(F, X)    \
    F(struct B_IteratorD_str, src, X)      \
    F(struct B_IteratorD_str, nxt, X)      \
    F(struct B_IteratorD_str, leaf_end, X) \
    F(struct B_IteratorD_str, base, X)
ACTON_GC_CHECK_FIELDS(struct B_IteratorD_str, B_IteratorD_strG_GCFIELDS, 1);

extern struct  B_IteratorD_strG_class  B_IteratorD_strG_methods;
B_IteratorD_str B_IteratorD_strG_new(B_str);
B_Iterator B_str_iter_init(B_IteratorD_str iter, B_str src);

// bytearray /////////////////////////////////////////////////////////////////////////////////////



struct B_bytearray {
    struct B_bytearrayG_class *$class;
    int64_t nbytes;
    unsigned char *str;      // nbytes bytes, not NUL-terminated
    int64_t capacity;
};
#define B_bytearrayG_GCFIELDS(F, X)  \
    F(struct B_bytearray, nbytes, X) \
    F(struct B_bytearray, str, X)    \
    F(struct B_bytearray, capacity, X)
ACTON_GC_CHECK_FIELDS(struct B_bytearray, B_bytearrayG_GCFIELDS, 1);

 
B_bytearray toB_bytearray(char *str); 
unsigned char *fromB_bytearray(B_bytearray b);

// Iterators over bytearrays ///////////////////////////////////////////////////////

typedef struct B_IteratorD_bytearray *B_IteratorD_bytearray; ;

struct B_IteratorD_bytearrayG_class {
    char *$name;
    GC_word $GCdescr;
    int $class_id;
    $SuperG_class $superclass;
    B_NoneType (*__init__)(B_IteratorD_bytearray, B_bytearray);
    void (*__serialize__)(B_IteratorD_bytearray,$Serial$state);
    B_IteratorD_bytearray (*__deserialize__)(B_IteratorD_bytearray,$Serial$state);
    bool (*__next__)(B_IteratorD_bytearray, $WORD *);
};

struct B_IteratorD_bytearray {
    struct B_IteratorD_bytearrayG_class *$class;
    B_bytearray src;
    int64_t nxt;
};
#define B_IteratorD_bytearrayG_GCFIELDS(F, X) \
    F(struct B_IteratorD_bytearray, src, X)   \
    F(struct B_IteratorD_bytearray, nxt, X)
ACTON_GC_CHECK_FIELDS(struct B_IteratorD_bytearray, B_IteratorD_bytearrayG_GCFIELDS, 1);

extern struct  B_IteratorD_bytearrayG_class  B_IteratorD_bytearrayG_methods;
B_IteratorD_bytearray B_IteratorD_bytearrayG_new(B_bytearray);
B_Iterator B_bytearray_iter_init(B_IteratorD_bytearray iter, B_bytearray src);

// bytes /////////////////////////////////////////////////////////////////////////////////////


struct B_bytes {
    struct B_bytesG_class *$class;
    int64_t nbytes;
    unsigned char *bytes;    // nbytes bytes, not NUL-terminated; NULL in a
                             // node
    B_bytes base;            // as in a str: the block or NULL, in a
                             // header whose bytes lie elsewhere
};
#define B_bytesG_GCFIELDS(F, X)  \
    F(struct B_bytes, nbytes, X) \
    F(struct B_bytes, bytes, X)  \
    F(struct B_bytes, base, X)
ACTON_GC_CHECK_FIELDS(struct B_bytes, B_bytesG_GCFIELDS, 1);

// A bytes node, as a str node
typedef struct B_bytesN *B_bytesN;
struct B_bytesN {
    struct B_bytesG_class *$class;
    int64_t nbytes;          // left->nbytes + right->nbytes
    unsigned char *bytes;    // NULL
    B_bytes left;
    B_bytes right;
    int64_t depth;
};

// The unadorned constructors borrow the input, which must be permanent
// storage that is never freed or changed, such as a string literal or a
// static table: other values made from the result can share it. Copy
// accepts any other input, collector memory included. The Length variants
// take an exact byte count, including embedded NUL bytes, without a
// terminator.
B_bytes actBytesFromCString(const char *str);
B_bytes actBytesFromCStringCopy(const char *str);
B_bytes actBytesFromCStringLength(const char *str, int64_t len);
B_bytes actBytesFromCStringLengthCopy(const char *str, int64_t len);

// A new bytes of len bytes, which the caller writes before anything else
// uses the value.
B_bytes actBytesUnfilled(int64_t len);

// Reading the bytes of a str or bytes, which is flat or a node.
//
// C code that returns the value, or a part of it, to Acton takes actStrFlat
// or actBytesFlat: the value itself when it is flat, else a new flat value
// with its bytes, which the caller holds while C uses them. C code that only
// reads the bytes in one run takes actStrRead or actBytesRead, which copy a
// node into a malloc'd buffer that the caller frees, or copies the bytes to
// a buffer of its own with actStrCopyTo or actBytesCopyTo. Code that can
// take the bytes in pieces walks them with the chunk cursor.
B_str actStrFlatten(B_str s);
B_bytes actBytesFlatten(B_bytes b);

static inline B_str actStrFlat(B_str s) {
    return __builtin_expect(s->bytes != NULL, 1) ? s : actStrFlatten(s);
}

static inline B_bytes actBytesFlat(B_bytes b) {
    return __builtin_expect(b->bytes != NULL, 1) ? b : actBytesFlatten(b);
}

// Copy all nbytes bytes to dst
void actStrCopyTo(unsigned char *dst, B_str s);
void actBytesCopyTo(unsigned char *dst, B_bytes b);

// The bytes of a value in one run, for C that only reads them: the value's
// own bytes when it is flat; for a node, a copy in a new malloc'd buffer,
// which is also stored in *copy for the caller to free, after the last read
// and in the handler of any raise in between. *copy is not changed for a
// flat value, so a caller sets it to NULL first. Raises MemoryError when
// malloc fails.
const unsigned char *actStrRead(B_str s, unsigned char *volatile *copy);
const unsigned char *actBytesRead(B_bytes b, unsigned char *volatile *copy);

// The chunk cursor: a value's bytes one leaf at a time, in order; a flat
// value is one leaf, and an empty one none. In a large value it finds
// leaves ahead of the one it hands out, so that their headers and bytes
// load while it hands out the ones before them. It lives in C locals only,
// so its stack and the leaves it has found are on the C stack, which the
// collector scans.
#define ACT_CHUNKS_AHEAD 16
// The bytes of a value from which a cursor finds leaves ahead: values of
// fewer are likely in the caches
#define ACT_CHUNKS_AHEAD_BYTES (8 << 20)
typedef struct act_chunks {
    $WORD value;             // the str or bytes walked
    int64_t pos;             // the offset of the next leaf
    int64_t sp;              // entries in use, or 0 in a walk that finds
                             // leaves ahead
    int64_t asp;             // entries in use in a walk that finds leaves
                             // ahead, else 0
    bool is_bytes;           // whether value is a bytes, else a str
    int32_t want;            // the leaves to find ahead, or 0 in a walk
                             // that hands out one leaf at a time
    int32_t head;            // the next leaf to hand out, in ahead
    int32_t count;           // the leaves found and not handed out
    int32_t same;            // the times in a row that loaded came again
    $WORD loaded;            // the leaf whose bytes were prefetched last
    $WORD ahead[ACT_CHUNKS_AHEAD]; // the leaves found, in order from head
    $WORD stack[96];         // the subtrees still to visit
} act_chunks;
void actStrChunks(act_chunks *it, B_str s);
void actBytesChunks(act_chunks *it, B_bytes b);
bool actChunkNext(act_chunks *it, const unsigned char **p, int64_t *n);


// Iterators over bytes ///////////////////////////////////////////////////////


typedef struct B_IteratorD_bytes *B_IteratorD_bytes; ;

struct B_IteratorD_bytesG_class {
    char *$name;
    GC_word $GCdescr;
    int $class_id;
    $SuperG_class $superclass;
    B_NoneType (*__init__)(B_IteratorD_bytes, B_bytes);
    void (*__serialize__)(B_IteratorD_bytes,$Serial$state);
    B_IteratorD_bytes (*__deserialize__)(B_IteratorD_bytes,$Serial$state);
    bool (*__next__)(B_IteratorD_bytes, $WORD *);
};

// As in an iterator over a str
struct B_IteratorD_bytes {
    struct B_IteratorD_bytesG_class *$class;
    B_bytes src;
    int64_t nxt;
    int64_t leaf_end;
    uintptr_t base;
};
#define B_IteratorD_bytesG_GCFIELDS(F, X)    \
    F(struct B_IteratorD_bytes, src, X)      \
    F(struct B_IteratorD_bytes, nxt, X)      \
    F(struct B_IteratorD_bytes, leaf_end, X) \
    F(struct B_IteratorD_bytes, base, X)
ACTON_GC_CHECK_FIELDS(struct B_IteratorD_bytes, B_IteratorD_bytesG_GCFIELDS, 1);

extern struct  B_IteratorD_bytesG_class  B_IteratorD_bytesG_methods;
B_IteratorD_bytes B_IteratorD_bytesG_new(B_bytes);
B_Iterator B_bytes_iter_init(B_IteratorD_bytes iter, B_bytes src);

// Internal auxiliary function /////////////////////////////////////////////

// For the methods in str.zig: the one-char strs of the ASCII chars, the empty
// str and bytes, the exceptions they raise, the parts of a join and new
// nodes over two values, which slices of nodes make. The str literals of
// generated code point to the strs too.
extern struct B_str ascii_char_strs[128];
extern struct B_str null_struct;
extern struct B_bytes null_bytes_struct;
extern struct B_MemoryError B_str_allocation_failed_error;
extern struct B_ValueError B_str_too_long_error;
extern struct B_ValueError B_str_empty_separator_error;
extern struct B_ValueError B_str_invalid_center_fill_error;
extern struct B_ValueError B_str_invalid_ljust_fill_error;
extern struct B_ValueError B_str_invalid_rjust_fill_error;
extern struct B_ValueError B_str_invalid_bytes_center_fill_error;
extern struct B_ValueError B_str_invalid_bytes_ljust_fill_error;
extern struct B_ValueError B_str_invalid_bytearray_center_fill_error;
extern struct B_ValueError B_str_invalid_bytearray_ljust_fill_error;
extern struct B_ValueError B_str_odd_hex_length_error;
extern struct B_ValueError B_str_invalid_hex_error;
extern struct B_ValueError B_str_expandtabs_too_long_error;
extern struct B_ValueError B_str_empty_bytes_separator_error;
extern struct B_ValueError B_str_empty_bytearray_separator_error;
_Noreturn void str_raise_index_error(int64_t i);
_Noreturn void str_raise_key_error(B_Show show, $WORD key, const char *message);
B_list_base str_join_parts(B_Iterable wit, $WORD iter);
void *str_new_view(const void *methods, size_t size);
void str_describe(void);
B_str str_node(B_str left, B_str right);
B_bytes bytes_node(B_bytes left, B_bytes right);
// join and * of str and bytes past the copy limit
B_str str_join(B_str sep, int64_t n, const B_str *parts);
B_bytes bytes_join(B_bytes sep, int64_t n, const B_bytes *parts);
B_str str_repeat(B_str s, int64_t n);
B_bytes bytes_repeat(B_bytes s, int64_t n);

// used in defining __str__ method for collection types (list, dict, set)
B_str B_strD_join_par(char lpar,B_list elems, char rpar);

B_str $default__str__(B_value);

// Raw indexing workers used when the compiler resolves a builtin witness.
B_str B_str_getitem(B_str s, int64_t i);
int64_t B_bytes_getitem(B_bytes str, int64_t i);
int64_t B_bytearray_getitem(B_bytearray self, int64_t i);
B_NoneType B_bytearray_setitem(B_bytearray self, int64_t i, int64_t val);
B_NoneType B_bytearray_delitem(B_bytearray self, int64_t i);

// Witness-free length getters used by generated code.
static inline int64_t B_str_len(B_str self) {
    return (int64_t)self->nchars;
}
static inline int64_t B_bytes_len(B_bytes self) {
    return (int64_t)self->nbytes;
}
static inline int64_t B_bytearray_len(B_bytearray self) {
    return (int64_t)self->nbytes;
}

// Witness-free string operations used by generated code and protocol wrappers.
bool B_str_eq_leaves(B_str a, B_str b);

static inline bool B_str_eq(B_str a, B_str b) {
    if (a == b)
        return true;
    if (a->nbytes != b->nbytes)
        return false;
    if (__builtin_expect(a->bytes != NULL && b->bytes != NULL, 1))
        return memcmp(a->bytes, b->bytes, a->nbytes) == 0;
    return B_str_eq_leaves(a, b);
}

// Whether s holds the n bytes at lit, for the name comparison of generated
// __get_attr__ code
bool B_str_eq_lit_leaves(B_str s, const char *lit, int64_t n);

static inline bool B_str_eq_lit(B_str s, const char *lit, int64_t n) {
    if (s->nbytes != n)
        return false;
    if (__builtin_expect(s->bytes != NULL, 1))
        return memcmp(s->bytes, lit, n) == 0;
    return B_str_eq_lit_leaves(s, lit, n);
}
B_str B_str_add(B_str s, B_str t);
// parts[0] + parts[1] + ... + parts[n - 1], for a chain of + that the
// compiler makes one call
B_str B_str_concat(int64_t n, const B_str *parts);

// Native string and byte-container operations shared with protocol wrappers.
int B_str_compare(B_str a, B_str b);
B_NoneType B_str_hash(B_str a, B_hasher h);
B_str B_str_zero(void);
B_str B_str_mul(B_str a, int64_t n);
B_str B_str_fromiter(B_Iterable wit2, $WORD iter);
bool B_str_contains(B_str s, B_str sub);
B_Iterator B_str_iter(B_str s);
B_str B_str_getslice(B_str s, B_slice slc);
bool B_bytes_eq(B_bytes a, B_bytes b);
bool B_bytes_lt(B_bytes a, B_bytes b);
bool B_bytes_contains(B_bytes str, int64_t n);
bool B_bytearray_eq(B_bytearray a, B_bytearray b);
bool B_bytearray_lt(B_bytearray a, B_bytearray b);
bool B_bytearray_contains(B_bytearray self, int64_t n);
B_NoneType B_bytes_hash(B_bytes a, B_hasher h);
B_Iterator B_bytes_iter(B_bytes str);
B_bytes B_bytes_getslice(B_bytes str, B_slice slc);
B_bytes B_bytes_add(B_bytes s, B_bytes t);
B_bytes B_bytes_concat(int64_t n, const B_bytes *parts);
B_bytes B_bytes_zero(void);
B_bytes B_bytes_mul(B_bytes a, int64_t n);
B_NoneType B_bytearray_insert(B_bytearray self, int64_t n, int64_t elem);
B_NoneType B_bytearray_append(B_bytearray self, int64_t elem);
B_NoneType B_bytearray_reverse(B_bytearray self);
B_Iterator B_bytearray_reversed(B_bytearray self);
B_bytearray B_bytearray_getslice(B_bytearray self, B_slice slc);
B_NoneType B_bytearray_setslice(B_bytearray self, B_Iterable wit2, B_slice slc, $WORD iter);
B_NoneType B_bytearray_delslice(B_bytearray self, B_slice slc);
B_bytearray B_bytearray_fromiter(B_Iterable wit2, $WORD iter);
B_Iterator B_bytearray_iter(B_bytearray str);
B_bytearray B_bytearray_add(B_bytearray a, B_bytearray b);
B_bytearray B_bytearray_zero(void);
B_bytearray B_bytearray_mul(B_bytearray a, int64_t n);
B_bytearray B_bytearray_iadd(B_bytearray a, B_bytearray b);
B_bytearray B_bytearray_imul(B_bytearray a, int64_t n);

// Witness-free formatting and truth workers.
bool B_str_bool(B_str self);
B_str B_str_str(B_str self);
B_str B_str_repr(B_str self);
bool B_bytes_bool(B_bytes self);
B_str B_bytes_str(B_bytes self);
B_str B_bytes_repr(B_bytes self);
bool B_bytearray_bool(B_bytearray self);
B_str B_bytearray_str(B_bytearray self);
B_str B_bytearray_repr(B_bytearray self);

// str(x) of a str x: x itself when it is a block or static, else a copy
// into a block of its own.
B_str B_str_from_str(B_str result);
