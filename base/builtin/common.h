
typedef void *$WORD;
#define B_None ($WORD)0

#define $long long
#define $int64 int64_t

// The __init__ of a class whose objects need none, in none.zig
void $default__init__($WORD);

// Checked conversions used by generated code for fixed-width integer
// constructors, in int.zig. The caller casts the checked wide result to its
// destination type.
int64_t $checked_int_from_i64(int64_t value, int64_t min, int64_t max, const char *type_name);
uint64_t $checked_uint_from_i64(int64_t value, uint64_t max, const char *type_name);
int64_t $checked_int_from_u64(uint64_t value, int64_t max, const char *type_name);
uint64_t $checked_uint_from_u64(uint64_t value, uint64_t max, const char *type_name);


// An object of class $T, initialized by __init__, and one for deserialize,
// registered before its attributes are restored. Both are in the kind of the
// field list of $T, as generated code allocates the objects of a class in
// <C>G_GCKIND. str.c allocates the values of str and bytes in the kinds of
// their forms instead (str_describe), and their iterators in the class kind.
// Memory of the pointer-free kind is not cleared, so __init__ or the
// deserializer writes every field of such a class. $NEW calls __init__ from
// the methods of $T, not through $t->$class, which the compiler would read
// back from the object after the barrier in acton_new.
#define $NEW($T, ...)       ({ $T $t = acton_new(sizeof(struct $T), &$T ## G_methods, \
                                                 ACTON_GC_KIND(struct $T, $T ## G_GCFIELDS)); \
                               $T ## G_methods.__init__($t, ##__VA_ARGS__); \
                               $t; })

// Registers $obj, which a deserializer allocated, under the number of its
// row, before its attributes are restored: they may lead back to it
#define $DREGISTER($obj, $state) B_dictD_setitem($state->done, toB_int($state->row_no-1), $obj)

#define $DNEW($T, $state)   ({ $T $t = acton_new(sizeof(struct $T), &$T ## G_methods, \
                                                 ACTON_GC_KIND(struct $T, $T ## G_GCFIELDS)); \
                               $DREGISTER($t, $state); \
                               $t; })

#define $ISINSTANCE($x,$T)  toB_bool($ISINSTANCE0($x,$T))

// $x is evaluated once. None (NULL) is an instance of no class.
#define $ISINSTANCE0($x,$T)  ({ \
                               $Super $isinstance_x = ($Super)($x); \
                               $SuperG_class $c = $isinstance_x == B_None ? NULL : $isinstance_x->$class; \
                               while($c && $c != ($SuperG_class)&$T ## G_methods) $c = $c->$superclass; \
                               $c != 0; \
                             })

#define $ISNOTNONE(x)       ((x) != B_None ? B_True : B_False)

#define $ISNOTNONE0(x)      ((x) != B_None)

#define $ISNONE(x)          ((x) != B_None ? B_False : B_True)

#define $ISNONE0(x)         ((x) == B_None)

#define $SKIPRES(cont)      (cont)

// Raise an existing exception, or construct one with per-call arguments.
#define RAISE_EXC(exc)      $RAISE((B_BaseException)(exc))
// Native errors with additional payloads have their own stateless Show policy.
// A C extension with a custom policy can pass it explicitly with RAISE_SHOW.
#define NATIVE_EXCEPTION_SHOW(exc) _Generic((exc), \
    B_IndexError: (B_Show)B_ShowD_IndexErrorG_witness, \
    B_KeyError: (B_Show)B_ShowD_KeyErrorG_witness, \
    B_FileNotFoundError: (B_Show)B_ShowD_FileNotFoundErrorG_witness, \
    default: (B_Show)B_ShowD_BaseExceptionG_witness)
// The exception is an object of a generated class, in the kind of its field
// list, which is never the pointer-free one, so it starts cleared.
#define RAISE_SHOW($T, show, ...) do { \
    $T acton_exception_ = acton_new(sizeof(struct $T), &$T ## G_methods, $T ## G_GCKIND); \
    acton_exception_->$class->__init__(acton_exception_, ##__VA_ARGS__); \
    ACTON_STORE(acton_exception_, acton_exception_->_exception_show, (B_value)(show)); \
    RAISE_EXC(acton_exception_); \
} while (0)
#define RAISE($T, ...) RAISE_SHOW($T, NATIVE_EXCEPTION_SHOW(($T)0), ##__VA_ARGS__)

// $FORMAT is now a C function in str.c

// The name of a class as Acton writes it, in class_hierarchy.zig
char *unmangle_name(char *input);
