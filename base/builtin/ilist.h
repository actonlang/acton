// ilist.zig and ilist_tree.zig have the immutable list. This is what C sees of
// it.
//
// An immutable list. It has one of three forms:
// - flat: data points at its elements and part is NULL. An empty ilist has
//   length 0 and may have data NULL.
// - a view of a flat one, made by a slice: data points into the array that
//   starts at part.
// - a tree, made by + and by slices of a tree: data is NULL, the length is
//   above ILIST_COPY_LIMIT, and part is a struct B_ilist_tree.
// Nothing reachable through data and part is written once the ilist is
// built, so ilists share arrays, leaves and nodes. A view or a tree keeps
// the whole arrays that it points into alive.
//
// freeze() turns a list into a flat ilist in place, so the two structs have
// one layout, with part in the place of capacity.
struct B_ilist {
    struct B_ilistG_class *$class;
    $WORD *data;
    int64_t length;
    void *part;
};
#define B_ilistG_GCFIELDS(F, X)  \
    F(struct B_ilist, data, X)   \
    F(struct B_ilist, length, X) \
    F(struct B_ilist, part, X)
ACTON_GC_CHECK_FIELDS(struct B_ilist, B_ilistG_GCFIELDS, 1);

_Static_assert(sizeof(struct B_list) == sizeof(struct B_ilist),
               "list and ilist must have the same size");
_Static_assert(offsetof(struct B_list, data) == offsetof(struct B_ilist, data),
               "list and ilist must have the same data offset");
_Static_assert(offsetof(struct B_list, length) == offsetof(struct B_ilist, length),
               "list and ilist must have the same length offset");
_Static_assert(offsetof(struct B_list, capacity) == offsetof(struct B_ilist, part),
               "part of an ilist must be in the place of capacity of a list");

enum {
    ILIST_BITS = 5,
    ILIST_WIDTH = 1 << ILIST_BITS,          // children of a node, elements of a leaf
    ILIST_COPY_LIMIT = ILIST_WIDTH,         // a slice of at most this many is a copy
    ILIST_ADD_COPY_LIMIT = 2 * ILIST_WIDTH, // a sum of at most this many is a copy
    ILIST_SLACK = 2                         // extra children that a join leaves in a node
};

// The elements of a tree are those of root followed by the tail. A node at
// shift s has children of at most 1 << s elements each, and root is at shift.
struct B_ilist_tree {
    struct B_ilist_node *root;
    $WORD *tail;
    uint8_t shift;                          // ILIST_BITS times the levels of nodes
    uint8_t tail_len;                       // 1 to ILIST_WIDTH
};

// A child is a node, or at shift ILIST_BITS a leaf, a pointer to its first
// element. Children past the last are NULL. In a node without sizes every
// child but the last is full; total[k] is the number of elements in children
// 0 to k, and past the last child it repeats the last value.
struct B_ilist_sizes {
    int64_t total[ILIST_WIDTH];
};
struct B_ilist_node {
    struct B_ilist_sizes *sizes;
    void *child[ILIST_WIDTH];
};

// The elements of il that lie next to element i, 0 <= i < length, in one
// array: the array, its length in *n and the index in il of its first element
// in *start. C code reads an ilist run by run, or element by element with
// B_ilist_getitem.
$WORD *B_ilist_run(B_ilist il, int64_t i, int64_t *start, int64_t *n);
// il itself if its elements lie in one array, else a flat copy
B_ilist B_ilist_contiguous(B_ilist il);

void B_ilistD___serialize__(B_ilist self, $Serial$state state);
B_ilist B_ilistD___deserialize__(B_ilist self, $Serial$state state);

// Operations that generated code and the protocol wrappers call
static inline int64_t B_ilist_len(B_ilist il) {
    return il->length;
}
bool B_ilist_bool(B_ilist self);
$WORD B_ilist_getitem(B_ilist il, int64_t n);
B_ilist B_ilist_getslice(B_ilist il, B_slice slc);
B_Iterator B_ilist_iter(B_ilist il);
B_Iterator B_ilist_reversed(B_ilist il);
B_ilist B_ilist_add(B_ilist a, B_ilist b);
B_ilist B_ilist_mul(B_ilist il, int64_t count);
B_ilist B_ilist_zero(void);
// Formatting uses the element Show witnesses, independently of stored hashing.
B_str B_ilist_str(B_ilist self, B_Show elements);

// Iterators over ilists //////////////////////////////////////////////////////

typedef struct B_IteratorD_ilist *B_IteratorD_ilist;

struct B_IteratorD_ilistG_class {
    char *$name;
    GC_word $GCdescr;
    int $class_id;
    $SuperG_class $superclass;
    void (*__init__)(B_IteratorD_ilist, B_ilist);
    void (*__serialize__)(B_IteratorD_ilist, $Serial$state);
    B_IteratorD_ilist (*__deserialize__)(B_IteratorD_ilist, $Serial$state);
    bool (*__next__)(B_IteratorD_ilist, $WORD *);
};

// nxt is the index of the next element of src. Element i of the run of src
// that ends at index run_end is at address base + i * sizeof($WORD). base is
// an integer, not traced, as src holds the run. run_end is 0 until the first
// element is read.
struct B_IteratorD_ilist {
    struct B_IteratorD_ilistG_class *$class;
    B_ilist src;
    int64_t nxt;
    int64_t run_end;
    uintptr_t base;
};
#define B_IteratorD_ilistG_GCFIELDS(F, X)     \
    F(struct B_IteratorD_ilist, src, X)       \
    F(struct B_IteratorD_ilist, nxt, X)       \
    F(struct B_IteratorD_ilist, run_end, X)   \
    F(struct B_IteratorD_ilist, base, X)
ACTON_GC_CHECK_FIELDS(struct B_IteratorD_ilist, B_IteratorD_ilistG_GCFIELDS, 1);

extern struct B_IteratorD_ilistG_class B_IteratorD_ilistG_methods;
B_Iterator B_ilist_iter_init(B_IteratorD_ilist iter, B_ilist src);

// ilist_tree.zig and ilist.zig mirror these C layouts and constants
_Static_assert(ILIST_ID == 71, "ilist.zig: class id");
_Static_assert(ILIST_BITS == 5, "ilist_tree.zig: bits");
_Static_assert(offsetof(struct B_ilist, data) == 8, "ilist_tree.zig: Ilist");
_Static_assert(offsetof(struct B_ilist, length) == 16, "ilist_tree.zig: Ilist");
_Static_assert(offsetof(struct B_ilist, part) == 24, "ilist_tree.zig: Ilist");
_Static_assert(offsetof(struct B_ilist_tree, tail) == 8, "ilist_tree.zig: Tree");
_Static_assert(offsetof(struct B_ilist_tree, shift) == 16, "ilist_tree.zig: Tree");
_Static_assert(offsetof(struct B_ilist_tree, tail_len) == 17, "ilist_tree.zig: Tree");
_Static_assert(offsetof(struct B_ilist_node, child) == 8, "ilist_tree.zig: Node");
_Static_assert(offsetof(struct B_IteratorD_ilist, src) == 8, "ilist.zig: IlistIterator");
_Static_assert(offsetof(struct B_IteratorD_ilist, nxt) == 16, "ilist.zig: IlistIterator");
_Static_assert(offsetof(struct B_IteratorD_ilist, run_end) == 24, "ilist.zig: IlistIterator");
_Static_assert(offsetof(struct B_IteratorD_ilist, base) == 32, "ilist.zig: IlistIterator");
_Static_assert(offsetof(struct B_ContainerD_ilist, W_EqD_AD_ContainerD_ilist) == 32, "ilist.zig: ContainerWitness");
_Static_assert(offsetof(struct B_EqD_ilist, W_EqD_AD_EqD_ilist) == 8, "ilist.zig: Witness");
_Static_assert(offsetof(struct B_OrdD_ilist, W_OrdD_AD_OrdD_ilist) == 8, "ilist.zig: Witness");
_Static_assert(offsetof(struct B_ShowD_ilist, W_ShowD_AD_ShowD_ilist) == 8, "ilist.zig: Witness");
