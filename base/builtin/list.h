/*
 * Numeric lists store 64-bit values in pointer-free memory. Use B_list_at
 * for boxed reads and B_list_capacity for the number of available slots.
 * Only boxed lists have an array of pointers. See list.zig and ../c_checks.zig.
 */
struct B_list {
  struct B_listG_class *$class;
  $WORD *data;
  int64_t capacity;
  int64_t length;
};
#define B_listG_GCFIELDS(F, X)    \
    F(struct B_list, data, X)     \
    F(struct B_list, capacity, X) \
    F(struct B_list, length, X)
ACTON_GC_CHECK_FIELDS(struct B_list, B_listG_GCFIELDS, 1);

// What the B_list_base functions below, which generated code calls, take
typedef B_list B_list_base;
_Static_assert(sizeof($WORD) != 8 || sizeof(struct B_list) == 32, "list header");
enum { B_LIST_BOXED, B_LIST_INT, B_LIST_FLOAT };
static inline int B_list_kind(B_list l) { return (int)(l->capacity >> 61); }
static inline int64_t B_list_capacity(B_list l) { return l->capacity & ((INT64_C(1) << 61) - 1); }
static inline $WORD B_list_at(B_list l, int64_t i);
B_list B_list_pack_int(B_list);
B_list B_list_pack_float(B_list);
B_NoneType B_list_append_int(B_list, int64_t);
B_NoneType B_list_append_float(B_list, double);

// Iterators over lists ///////////////////////////////////////////////////////

typedef struct B_IteratorD_list *B_IteratorD_list;

struct B_IteratorD_listG_class {
  char *$name;
  GC_word $GCdescr;
  int $class_id;
  $SuperG_class $superclass;
  void (*__init__)(B_IteratorD_list, B_list);
  void (*__serialize__)(B_IteratorD_list,$Serial$state);
  B_IteratorD_list (*__deserialize__)(B_IteratorD_list,$Serial$state);
  bool (*__next__)(B_IteratorD_list, $WORD *);
};

struct B_IteratorD_list {
  struct B_IteratorD_listG_class *$class;
  $WORD src;
  B_list_base data;
  int64_t nxt;
};
#define B_IteratorD_listG_GCFIELDS(F, X) \
    F(struct B_IteratorD_list, src, X)   \
    F(struct B_IteratorD_list, data, X)  \
    F(struct B_IteratorD_list, nxt, X)
ACTON_GC_CHECK_FIELDS(struct B_IteratorD_list, B_IteratorD_listG_GCFIELDS, 1);

extern struct B_IteratorD_listG_class B_IteratorD_listG_methods;

static inline B_Iterator B_list_base_iter_init(B_IteratorD_list iter, $WORD src) {
    iter->$class = &B_IteratorD_listG_methods;
    iter->src = src;
    iter->data = (B_list_base)src;
    iter->nxt = 0;
    return (B_Iterator)iter;
}

// Read the current length and storage on every step. The loop body
// can change the list, including through another reference.
static inline bool B_IteratorD_listD_next(B_IteratorD_list self, $WORD *out) {
    if (self->nxt >= self->data->length)
        return false;
    *out = B_list_at(self->data, self->nxt++);
    return true;
}

// An empty list with room for capacity elements
B_list B_listD_new(int64_t capacity);

// The operations that generated code calls without a witness. One that makes a
// list takes the class of the result last, which is always that of list.
B_list_base B_list_base_new(int64_t capacity, $SuperG_class cls);
B_NoneType B_list_base_append(B_list_base lst, $WORD elem);
B_NoneType B_list_base_setitem(B_list_base lst, int64_t n, $WORD val);
B_NoneType B_list_base_delitem(B_list_base lst, int64_t n);
B_list_base B_list_base_getslice(B_list_base lst, B_slice slc, $SuperG_class cls);
B_Iterator B_list_base_iter(B_list_base lst);
B_Iterator B_list_base_reversed(B_list_base lst, $SuperG_class cls);
B_list_base B_list_base_add(B_list_base lst, B_list_base other, $SuperG_class cls);
B_list_base B_list_base_mul(B_list_base lst, int64_t n, $SuperG_class cls);
B_NoneType B_list_base_insert(B_list_base lst, int64_t n, $WORD elem);
B_NoneType B_list_base_reverse(B_list_base lst);
B_NoneType B_list_base_delslice(B_list_base lst, B_slice slc);
B_NoneType B_list_base_setslice(B_list_base lst, B_Iterable wit, B_slice slc, $WORD src);

// Keep the checked read visible to the caller so an indexed loop over
// range(len(xs)) can eliminate the check when the length is stable.
extern const struct B_str list_getitem_msg;
static inline $WORD B_list_base_getitem(B_list_base lst, int64_t n) {
    int64_t len = lst->length;
    int64_t ix0 = n < 0 ? len + n : n;
    if (ix0 < 0 || ix0 >= len)
        B_IndexError_raise(ix0, (B_str)&list_getitem_msg);
    return B_list_at(lst, ix0);
}

static inline int64_t B_list_base_len(B_list_base lst) {
    return lst->length;
}

// Retain the receiver result without adding an out-of-line adapter call.
B_NoneType B_list_base_extend(B_list_base lst, B_list_base other);
void B_list_base_imul(B_list_base lst, int64_t n);
static inline __attribute__((always_inline)) B_list_base B_list_base_iadd(B_list_base lst, B_list_base other) {
    B_list_base_extend(lst, other);
    return lst;
}
static inline __attribute__((always_inline)) B_list_base B_list_base_irepeat(B_list_base lst, int64_t n) {
    B_list_base_imul(lst, n);
    return lst;
}

bool B_list_bool(B_list self);

void B_listD___serialize__(B_list self, $Serial$state state);
B_list B_listD___deserialize__(B_list self, $Serial$state state);
