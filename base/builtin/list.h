 
/*
 * Common prefix shared by list and ilist.  The concrete structs deliberately
 * retain their historical field layout: quite a bit of runtime C code reads
 * list fields directly. Shared base entry points serve both generic protocol
 * wrappers and concrete calls in generated C.
 */
typedef struct B_list_base *B_list_base;

// The longest list, in elements. The data of a list then takes at most
// INT64_MAX bytes, so its size in bytes, the length times sizeof($WORD), never
// overflows, and neither does the sum of two lengths or a doubled capacity. It
// is far more than any machine has memory for.
#define MAX_LIST_LEN (INT64_MAX / (int64_t)sizeof($WORD))

struct __attribute__((__may_alias__)) B_list_base {
  $SuperG_class $class;
  $WORD *data;
  int64_t length;
  int64_t capacity;
};

struct B_list {
  struct B_listG_class *$class;
  $WORD *data;
  int64_t length;
  int64_t capacity;
};
#define B_listG_GCFIELDS(F, X)  \
    F(struct B_list, data, X)   \
    F(struct B_list, length, X) \
    F(struct B_list, capacity, X)
ACTON_GC_CHECK_FIELDS(struct B_list, B_listG_GCFIELDS, 1);

struct B_ilist {
  struct B_ilistG_class *$class;
  $WORD *data;
  int64_t length;
  int64_t capacity;
};
#define B_ilistG_GCFIELDS(F, X)  \
    F(struct B_ilist, data, X)   \
    F(struct B_ilist, length, X) \
    F(struct B_ilist, capacity, X)
ACTON_GC_CHECK_FIELDS(struct B_ilist, B_ilistG_GCFIELDS, 1);

_Static_assert(sizeof(struct B_list_base) == sizeof(struct B_list),
               "generic list and list must have the same size");
_Static_assert(sizeof(struct B_list_base) == sizeof(struct B_ilist),
               "generic list and ilist must have the same size");
_Static_assert(offsetof(struct B_list_base, data) == offsetof(struct B_list, data),
               "generic list and list must have the same data offset");
_Static_assert(offsetof(struct B_list_base, data) == offsetof(struct B_ilist, data),
               "generic list and ilist must have the same data offset");
_Static_assert(offsetof(struct B_list_base, length) == offsetof(struct B_list, length),
               "generic list and list must have the same length offset");
_Static_assert(offsetof(struct B_list_base, length) == offsetof(struct B_ilist, length),
               "generic list and ilist must have the same length offset");
_Static_assert(offsetof(struct B_list_base, capacity) == offsetof(struct B_list, capacity),
               "generic list and list must have the same capacity offset");
_Static_assert(offsetof(struct B_list_base, capacity) == offsetof(struct B_ilist, capacity),
               "generic list and ilist must have the same capacity offset");
/*
extern struct B_SequenceD_list *B_SequenceD_listG_witness;
extern struct B_CollectionD_SequenceD_list *B_CollectionD_SequenceD_listG_witness;
*/

// Iterators over lists ///////////////////////////////////////////////////////

typedef struct B_IteratorD_list *B_IteratorD_list; ;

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

extern struct  B_IteratorD_listG_class  B_IteratorD_listG_methods;
B_IteratorD_list B_IteratorD_listG_new(B_list);
B_Iterator B_list_base_iter_init(B_IteratorD_list iter, $WORD src);

//convenience functions used at various places.
B_list B_listD_new(int64_t capacity);
B_list B_listD_copy(B_list lst);
B_ilist B_ilistD_new(int64_t capacity);

// Shared operations called directly by generated code and protocol wrappers.
B_list_base B_list_base_new(int64_t capacity, $SuperG_class cls);
B_NoneType B_list_base_append(B_list_base lst, $WORD elem);
$WORD B_list_base_getitem(B_list_base lst, int64_t n);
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

// Formatting uses the element Show witnesses, independently of stored hashing.
bool B_list_bool(B_list self);
bool B_ilist_bool(B_ilist self);
B_str B_ilist_str(B_ilist self, B_Show elements);

B_str B_list_base_str(B_list_base self, B_Show elements);
