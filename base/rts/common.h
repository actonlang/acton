#pragma once
#include <stddef.h>
#include <stdlib.h>

#define GC_THREADS 1
#ifdef _WIN32
#include <winsock2.h>
#endif
#include <gc.h>
// GC_I_NORMAL and GC_I_PTRFREE, the collector's kinds for acton_new
#include <gc/gc_inline.h>
// GC_make_descriptor and its bitmaps, for ACTON_GC_DESCRIBE
#include <gc/gc_typed.h>
// The tags of the collector's descriptors, for ACTON_GC_DESCRIBE, and its
// mark procedures, for the scan functions of tables
#include <gc/gc_mark.h>
#include "wbar.h"

typedef void *(*acton_malloc_func)(size_t size);
typedef void *(*acton_malloc_func)(size_t size);
typedef void *(*acton_realloc_func)(void* ptr, size_t size);
typedef void *(*acton_calloc_func)(size_t count, size_t size);
typedef void (*acton_free_func)(void* ptr);
typedef char *(*acton_strdup_func)(const char* s);
typedef char *(*acton_strndup_func)(const char* s, size_t n);

typedef struct {
    // Cleared memory for acton_malloc. acton_replace_allocator derives it
    // from calloc_func: GC_malloc itself with the collector, so that
    // acton_malloc is one indirect tail call that passes its argument on as
    // it is
    acton_malloc_func malloc_cleared;
    acton_malloc_func malloc;
    acton_malloc_func malloc_atomic;
    acton_realloc_func realloc;
    acton_calloc_func calloc;
    acton_free_func free;
    acton_strdup_func strdup;
    acton_strndup_func strndup;
} acton__allocator_t;

// The allocator that acton_malloc and the others call. builtin/int.zig and
// builtin/common.zig call it directly for what they make: LTO inlines
// acton_malloc and acton_malloc_atomic into C callers but cannot see Zig code.
extern acton__allocator_t acton__allocator;

void acton_init_malloc();

// malloc_func, malloc_atomic_func, calloc_func, strdup_func and strndup_func
// must return a new object, because the acton_* functions that call them are
// declared with GC_ATTR_MALLOC below.
int acton_replace_allocator(acton_malloc_func malloc_func,
                            acton_malloc_func malloc_atomic_func,
                            acton_realloc_func realloc_func,
                            acton_calloc_func calloc_func,
                            acton_free_func free_func,
                            acton_strdup_func strdup_func,
                            acton_strndup_func strndup_func);


// acton_malloc and the other allocation functions that use acton__allocator
// call the allocator, the C library or the collector, through its function
// pointers, so the attributes of malloc, GC_malloc and the others do not reach
// the callers. Each declaration here states the attributes of the allocator
// functions it calls, as gc.h declares them for GC_malloc and the others.
//
// GC_ATTR_MALLOC says that the returned pointer aliases no pointer that exists
// when the function returns, and that the new object holds no pointers to
// existing objects. A store into the new object therefore changes no other
// memory. Without that, a byte store may change any memory, including the
// fields the caller loaded s->bytes and res->bytes from, so a loop like
// res->bytes[i] = s->bytes[t] has to load s->bytes and res->bytes again
// after every byte. With it, the caller keeps loaded pointers and values in
// registers across the stores, and the compiler can vectorize a loop that
// copies into the new object. GC_ATTR_ALLOC_SIZE and GC_ATTR_CALLOC_SIZE give the size of the
// returned object, which __builtin_object_size reports.
GC_ATTR_MALLOC GC_ATTR_ALLOC_SIZE(1) void *acton_malloc(size_t size);
GC_ATTR_MALLOC GC_ATTR_ALLOC_SIZE(1) void *acton_malloc_atomic(size_t size);
// The returned object may be the old one, and it holds the old contents with
// their pointers to existing objects, so only its size is declared.
GC_ATTR_ALLOC_SIZE(2) void *acton_realloc(void* ptr, size_t size);
// Like acton_realloc, for a buffer that holds no pointers to GC memory: a new
// buffer (ptr NULL) is allocated pointer-free
GC_ATTR_ALLOC_SIZE(2) void *acton_realloc_atomic(void* ptr, size_t size);
GC_ATTR_MALLOC GC_ATTR_CALLOC_SIZE(1, 2)
void *acton_calloc(size_t count, size_t size);
void acton_free(void* ptr);
GC_ATTR_MALLOC char *acton_strdup(const char *s);
GC_ATTR_MALLOC char *acton_strndup(const char *s, size_t n);

// The collector kind of objects of a class whose class struct holds the
// descriptor of their pointer words ($GCdescr, see
// base/builtin/class_hierarchy.h): the class kind. The collector reads the
// descriptor through the first word and scans only those words, so the
// integer fields of such an object keep nothing alive and the write barrier
// checker does not take them for pointers. acton_init_alloc makes the kind
// right after GC_INIT, so that the collector numbers it 4.
#define ACTON_GC_CLASS_KIND 4

// The count kinds, for objects whose pointers are exactly words 1 to p
// (ACTON_GC_KIND): kind ACTON_GC_CLASS_KIND + p, for p from 1 to
// ACTON_GC_COUNT_KINDS, has the bitmap descriptor of words 1 to p. The
// collector scans an object of a count kind by the descriptor of the kind,
// with no load of the object's class, which the class kind takes for every
// object it marks. acton_init_alloc makes them right after the class kind,
// so that the collector numbers them 5 to 11.
#define ACTON_GC_COUNT_KINDS 7
#define ACTON_GC_FIRST_COUNT_KIND (ACTON_GC_CLASS_KIND + 1)
#define ACTON_GC_LAST_COUNT_KIND (ACTON_GC_CLASS_KIND + ACTON_GC_COUNT_KINDS)
// Uses kind once, as a macro that takes a kind must (ACTON_GC_KIND)
#define ACTON_GC_IS_COUNT_KIND(kind)                                         \
    ((unsigned)(kind) - ACTON_GC_FIRST_COUNT_KIND < ACTON_GC_COUNT_KINDS)

// Memory for an object of the class kind: from the C library while modules
// initialize, like acton_malloc, else from the collector. Cleared.
GC_ATTR_MALLOC GC_ATTR_ALLOC_SIZE(1) void *acton_malloc_class(size_t size);

// Memory for an object of count kind ACTON_GC_CLASS_KIND + 1 to
// ACTON_GC_CLASS_KIND + 7, one function for each kind, as acton_malloc_class
// gives it for the class kind. Each takes the memory from a function of the
// collector that has the kind as a constant.
GC_ATTR_MALLOC GC_ATTR_ALLOC_SIZE(1) void *acton_malloc_count1(size_t size);
GC_ATTR_MALLOC GC_ATTR_ALLOC_SIZE(1) void *acton_malloc_count2(size_t size);
GC_ATTR_MALLOC GC_ATTR_ALLOC_SIZE(1) void *acton_malloc_count3(size_t size);
GC_ATTR_MALLOC GC_ATTR_ALLOC_SIZE(1) void *acton_malloc_count4(size_t size);
GC_ATTR_MALLOC GC_ATTR_ALLOC_SIZE(1) void *acton_malloc_count5(size_t size);
GC_ATTR_MALLOC GC_ATTR_ALLOC_SIZE(1) void *acton_malloc_count6(size_t size);
GC_ATTR_MALLOC GC_ATTR_ALLOC_SIZE(1) void *acton_malloc_count7(size_t size);

// Memory for an object of count kind kind, as acton_malloc_count1 to
// acton_malloc_count7 give it, where the kind is known only at run time.
// The collector reads the kind from its argument.
GC_ATTR_MALLOC GC_ATTR_ALLOC_SIZE(1) void *acton_malloc_count(size_t size, int kind);

// An object of a class: size bytes whose first word, $class, points to the
// class struct methods. $class is stored before the caller writes any field.
// kind is a constant at every call but the one in $closure_deserialize, which
// takes it from the layout of the closure: GC_I_NORMAL gives memory that the
// collector scans whole, from acton_malloc, cleared, ACTON_GC_CLASS_KIND
// memory that it scans by the descriptor of the class, from
// acton_malloc_class, cleared, a count kind memory that it scans by the
// descriptor of the kind, from the one of acton_malloc_count1 to
// acton_malloc_count7 for that kind, cleared, and GC_I_PTRFREE memory that it
// does not scan, from acton_malloc_atomic, not cleared, so the caller writes
// every field. A count kind that is not a constant after inlining takes
// acton_malloc_count instead: the kind in $closure_deserialize, and every
// count kind in C compiled without optimization, as the generated code of a
// Debug build, where __builtin_constant_p is 0. The test of
// __builtin_constant_p keeps the switch out of such a call, which would
// otherwise keep every case of it. Always inlined: an out-of-line copy would
// store $class after a call that is not a tail call, which costs a frame on
// every allocation.
//
// Zig code cannot call it, so make in builtin/common.zig does the same,
// unfilled and tuple3 in builtin/str.zig and tuple2 in builtin/int.zig
// allocate as it does for GC_I_NORMAL, and box and complex in builtin/int.zig
// as it does for GC_I_PTRFREE: keep them in step.
__attribute__((__always_inline__))
static inline void *acton_new(size_t size, const void *methods, int kind) {
    void *p;
    if (kind == ACTON_GC_CLASS_KIND) {
        p = acton_malloc_class(size);
        *(const void **)p = methods;
        // The collector scans nothing in an object of the class kind whose
        // first word is NULL, so no store of a field may come before the
        // store of $class, also not after link-time inlining
        __asm__ __volatile__("" : : : "memory");
        return p;
    }
    if (ACTON_GC_IS_COUNT_KIND(kind)) {
        if (__builtin_constant_p(kind)) {
            switch (kind) {
            case ACTON_GC_CLASS_KIND + 1:
                p = acton_malloc_count1(size);
                break;
            case ACTON_GC_CLASS_KIND + 2:
                p = acton_malloc_count2(size);
                break;
            case ACTON_GC_CLASS_KIND + 3:
                p = acton_malloc_count3(size);
                break;
            case ACTON_GC_CLASS_KIND + 4:
                p = acton_malloc_count4(size);
                break;
            case ACTON_GC_CLASS_KIND + 5:
                p = acton_malloc_count5(size);
                break;
            case ACTON_GC_CLASS_KIND + 6:
                p = acton_malloc_count6(size);
                break;
            case ACTON_GC_CLASS_KIND + 7:
                p = acton_malloc_count7(size);
                break;
            default:
                p = acton_malloc_count(size, kind);
            }
        } else {
            p = acton_malloc_count(size, kind);
        }
    } else {
        p = kind == GC_I_PTRFREE ? acton_malloc_atomic(size) : acton_malloc(size);
    }
    *(const void **)p = methods;
    return p;
}

// Like acton_new, but straight from the collector, not through the
// allocator table, which holds the C library's functions while modules
// initialize. Only $NEWACTOR, B_MsgG_new, $ConstructionBegin and $CONSTCONT
// use it. The top level of a module has effect mut at most, so it calls
// neither the constructors of actors, which have effect com and call
// $NEWACTOR and $ConstructionBegin, nor code of effect proc or action.
// B_MsgG_new makes the messages of $ASYNC, $AFTER, $AFTER_NOW and
// $COMPLETED. The RTS and the generated code call these four and $CONSTCONT
// only from code of effect proc or action, such as B_ActorD___startup__,
// the action __startup__ of Actor, and the action closures that the event
// loops call. A C extension that calls them from a def, also through the
// __asyn__ of an action, relies on that def not running while modules
// initialize. BOOTSTRAP calls $ConstructionBegin and $NEWACTOR, the latter
// also through $ROOT, and main() calls BOOTSTRAP and starts the event loops
// only after module initialization. The deserializers of B_Msg and B_Actor
// allocate with acton_new instead: the builtin deserialize(), which the top
// level of a module can call, runs them. kind is a constant at every call,
// and never a count kind: the other three pass the class or the normal
// kind, and $NEWACTOR checks the kind of the actor. GC_malloc_client_kind
// allocates the class kind, the client kind that the collector is built for.
__attribute__((__always_inline__))
static inline void *acton_new_gc(size_t size, const void *methods, int kind) {
    void *p;
    if (kind == ACTON_GC_CLASS_KIND) {
        p = GC_malloc_client_kind(size);
        *(const void **)p = methods;
        // As in acton_new
        __asm__ __volatile__("" : : : "memory");
        return p;
    }
    p = kind == GC_I_PTRFREE ? GC_malloc_atomic(size) : GC_malloc(size);
    *(const void **)p = methods;
    return p;
}

// The field list of a struct T that starts with $class is a macro
// FIELDS(F, X) that applies F(S, f, X) to every member f after $class, in the
// struct S that declares f: T itself, or the struct of a parent class, whose
// members a subclass struct starts with. X is an argument of the operator F,
// which the list passes on as it is. The collector scans exactly the members
// of pointer type, a word each, atomic pointers among them. A member counts
// as a pointer only if its type is the type of the expression ((void)0, f) or
// that type made _Atomic. That expression turns an array into a pointer to
// its first element and drops _Atomic, so a member of an array type is
// neither a pointer nor a scalar here, like a member of a struct or union
// type, and a member of an atomic pointer type, as _exception_show of an
// exception, is a pointer.
#define ACTON_GC_TYPE_CLASS(S, f) __builtin_classify_type(((S *)0)->f)
#define ACTON_GC_IS_POINTER(S, f)                                            \
    (ACTON_GC_TYPE_CLASS(S, f) == 5 &&                                       \
     (__builtin_types_compatible_p(__typeof__(((S *)0)->f),                  \
                                   __typeof__(((void)0, ((S *)0)->f))) ||    \
      __builtin_types_compatible_p(__typeof__(((S *)0)->f),                  \
                                   _Atomic(__typeof__(((void)0, ((S *)0)->f))))))
// Integers, characters, enumerations, booleans, floating point numbers,
// complex numbers and vectors of numbers, as the acton_vec8 of a
// FixedArray[8, float]
#define ACTON_GC_IS_SCALAR(S, f)                                             \
    (ACTON_GC_TYPE_CLASS(S, f) == 1 || ACTON_GC_TYPE_CLASS(S, f) == 2 ||     \
     ACTON_GC_TYPE_CLASS(S, f) == 3 || ACTON_GC_TYPE_CLASS(S, f) == 4 ||     \
     ACTON_GC_TYPE_CLASS(S, f) == 8 || ACTON_GC_TYPE_CLASS(S, f) == 9 ||     \
     ACTON_GC_TYPE_CLASS(S, f) == 19)
#define ACTON_GC_WORDS(T) (sizeof(T) / sizeof(GC_word))
#define ACTON_GC_FIRST_WORD(S, f) (offsetof(S, f) / sizeof(GC_word))
#define ACTON_GC_LAST_WORD(S, f) \
    ((offsetof(S, f) + sizeof(((S *)0)->f) - 1) / sizeof(GC_word))
// The mask of the words from first to last that lie in chunk k of a struct,
// the 64 words from word 64 * k, with bit i for word 64 * k + i
#define ACTON_GC_IN_CHUNK(w, k) ((long long)(w) - 64LL * (k))
#define ACTON_GC_CHUNK_MASK(k, first, last)                                  \
    (ACTON_GC_IN_CHUNK(last, k) < 0 || ACTON_GC_IN_CHUNK(first, k) > 63      \
     ? (GC_word)0                                                            \
     : (((GC_word)2 << (ACTON_GC_IN_CHUNK(last, k) > 63                      \
                        ? 63 : ACTON_GC_IN_CHUNK(last, k) & 63)) - 1)        \
       & ~(((GC_word)1 << (ACTON_GC_IN_CHUNK(first, k) < 0                   \
                           ? 0 : ACTON_GC_IN_CHUNK(first, k) & 63)) - 1))
// Field list operators: the members that are neither a pointer nor a scalar,
// the members of pointer type, and the mask of the words of chunk k that each
// member covers
#define ACTON_GC_COUNT_OTHER(S, f, X) + !(ACTON_GC_IS_POINTER(S, f) || ACTON_GC_IS_SCALAR(S, f))
#define ACTON_GC_COUNT_POINTER(S, f, X) + ACTON_GC_IS_POINTER(S, f)
#define ACTON_GC_COVER(S, f, k) \
    | ACTON_GC_CHUNK_MASK(k, ACTON_GC_FIRST_WORD(S, f), ACTON_GC_LAST_WORD(S, f))
#define ACTON_GC_ALL_WORDS(T, k) ACTON_GC_CHUNK_MASK(k, 1, ACTON_GC_WORDS(T) - 1)
// Stops the build unless every member of the field list is a pointer or a
// scalar and every word of T after $class lies in a member of the list. A
// pointer member left out of the list leaves its word out, since a pointer
// is a word of its own, and a word that holds only alignment padding lies in
// no member, so it stops the build too. The words are checked in chunks of
// 64. ACTON_GC_CHECK_FIELDS checks chunk 0 and that T has at most n chunks,
// and ACTON_GC_CHECK_WORDS checks chunk k, for each further chunk.
#define ACTON_GC_CHECK_FIELDS(T, FIELDS, n)                                  \
    _Static_assert(ACTON_GC_WORDS(T) <= 64 * (n),                            \
                   #T ": more words than the " #n " chunks of 64 words of its field list check"); \
    _Static_assert((0 FIELDS(ACTON_GC_COUNT_OTHER, 0)) == 0,                 \
                   #T ": a member of the field list is neither a pointer nor a scalar"); \
    ACTON_GC_CHECK_WORDS(T, FIELDS, 0)
#define ACTON_GC_CHECK_WORDS(T, FIELDS, k)                                   \
    _Static_assert((0 FIELDS(ACTON_GC_COVER, k)) == ACTON_GC_ALL_WORDS(T, k), \
                   #T ": a member is missing from the field list")
// Stops the build unless every member of PFIELDS, the list of the parent that
// the list of T starts with, ends at or before the start of f, the first
// member that T declares itself. The entries of the parent name the struct of
// the parent, so the check of the words passes a struct T that lacks a member
// of its parent as long as the members of T cover the words. An entry of the
// parent then names a word that holds another member in T, and a pointer of T
// in a word that only a scalar entry of the parent names is left out of the
// descriptor. The members that T declares itself follow in its list in the
// order of the struct, so with this check on every list that starts with the
// list of a parent, no two members of a list overlap.
#define ACTON_GC_ENDS_AFTER(S, f, off) + (offsetof(S, f) + sizeof(((S *)0)->f) > (off))
#define ACTON_GC_CHECK_PARENT(T, PFIELDS, f)                                 \
    _Static_assert((0 PFIELDS(ACTON_GC_ENDS_AFTER, offsetof(T, f))) == 0,    \
                   #T ": a member of the parent's field list ends after"     \
                   " the start of " #f ", the first member that " #T         \
                   " declares itself")

// The collector kind for the objects of struct T that are allocated by its
// field list, as generated code, $NEW and $DNEW allocate them:
// - the pointer-free kind if no member is a pointer;
// - the normal kind, which scans every word, if every member is a pointer;
// - count kind ACTON_GC_CLASS_KIND + p if the pointer members are exactly
//   words 1 to p, for p from 1 to ACTON_GC_COUNT_KINDS, with scalars after
//   them;
// - the class kind for any other layout: a pointer after a scalar, or more
//   than ACTON_GC_COUNT_KINDS pointers before one.
// C code that allocates an object by hand names the kind at the site,
// whatever the field list gives. Where the C code of base makes lists,
// flatdicts and bytearrays, and the iterators of lists and flatdicts, by
// hand, it names the normal kind, and for the iterators of str and bytes the
// class kind. Zig code gives an object the kind of its struct, which kindOf
// in builtin/common.zig computes as this macro does for a field list of the
// same layout, or names a kind at the site: dict.zig and set.zig name the
// normal kind for the dicts and sets that they make and for the iterators
// that iter() of a dict or a set and keys(), values() and items() of a dict
// give, and hash_table.zig and slot_table.zig name the class kind for the
// tables of dicts, idicts, sets and isets.
// Where every member is a pointer, every word after $class is a pointer
// member: ACTON_GC_CHECK_FIELDS, which the build runs on every list, stops it
// unless every such word lies in a member, and a pointer is a word of its own.
// Every use of <C>G_GCKIND passes the field list again, and each pass costs
// the C compiler about as much as the members of the list, so the macro
// passes it once, with ACTON_GC_KIND_BIT, to a value v:
// - bit 8, ACTON_GC_SCALAR, for a member that is not a pointer;
// - bit 7, ACTON_GC_LATE, for a pointer after word 7, whatever its word;
// - bit w - 1 for a pointer in word w, from 1 to 7.
// ACTON_GC_KIND_OF reads v several times, so v is an enumeration constant,
// which the macro declares in a struct, and the kind is the size of an
// array in that struct, less 1. The C compiler computes both as it lays out
// the struct, so it emits no code for them, also not the checks of
// -fsanitize=undefined. __COUNTER__ gives each expansion of the macro a
// constant of its own. The preprocessor expands a macro argument once and
// copies the result to each use of the parameter, so a macro that takes a
// kind uses it once: two copies declare one constant twice, which stops the
// build.
#define ACTON_GC_LATE (1 << ACTON_GC_COUNT_KINDS)
#define ACTON_GC_SCALAR (2 << ACTON_GC_COUNT_KINDS)
#define ACTON_GC_KIND_BIT(S, f, X)                                           \
    | (!ACTON_GC_IS_POINTER(S, f) ? ACTON_GC_SCALAR                          \
       : 1 << (ACTON_GC_FIRST_WORD(S, f) <= ACTON_GC_COUNT_KINDS             \
               ? ACTON_GC_FIRST_WORD(S, f) - 1 : ACTON_GC_COUNT_KINDS))
// The kind of v. Its pointer bits, the bits below ACTON_GC_SCALAR, name
// words 1 to p, for p from 1 to 7, if they are the lowest p bits, which
// adding 1 clears, and ACTON_GC_LATE is not one of them.
#define ACTON_GC_KIND_OF(v)                                                  \
    ((v) == 0 || (v) == ACTON_GC_SCALAR ? GC_I_PTRFREE                       \
     : !((v) & ACTON_GC_SCALAR) ? GC_I_NORMAL                                \
     : ((v) & ((v) + 1) & (ACTON_GC_SCALAR - 1)) == 0 && !((v) & ACTON_GC_LATE) \
     ? ACTON_GC_CLASS_KIND + __builtin_popcount((v) & (ACTON_GC_SCALAR - 1))  \
     : ACTON_GC_CLASS_KIND)
#define ACTON_GC_CAT(a, b) a##b
#define ACTON_GC_KIND(T, FIELDS) ACTON_GC_KIND_N(FIELDS, __COUNTER__)
#define ACTON_GC_KIND_N(FIELDS, n) ACTON_GC_KIND_V(FIELDS, ACTON_GC_CAT(acton_gc_v_, n))
#define ACTON_GC_KIND_V(FIELDS, v)                                           \
    ((int)sizeof(((struct {                                                  \
        enum { v = 0 FIELDS(ACTON_GC_KIND_BIT, 0) } acton_gc_v_;             \
        char acton_gc_kind_[1 + ACTON_GC_KIND_OF(v)];                        \
    } *)0)->acton_gc_kind_) - 1)

#define ACTON_GC_SET_BIT(S, f, bm)                                           \
    if (ACTON_GC_IS_POINTER(S, f))                                           \
        GC_set_bit(bm, ACTON_GC_FIRST_WORD(S, f));
// A bitmap descriptor names the pointer words of an object in the bits above
// its tag GC_DS_BITMAP, word 0 in the most significant bit, so it names the
// first 62 words. ACTON_GC_BITMAP_BIT is the bit of a pointer member, where
// the mask keeps the shift in range for a member after word 63, and
// ACTON_GC_COUNT_FAR_POINTER counts the pointer members after word 61.
#define ACTON_GC_BITMAP_WORDS (64 - GC_DS_TAG_BITS)
#define ACTON_GC_BITMAP_BIT(S, f, X)                                         \
    | (ACTON_GC_IS_POINTER(S, f)                                             \
       ? (GC_word)1 << (63 - (ACTON_GC_FIRST_WORD(S, f) & 63)) : (GC_word)0)
#define ACTON_GC_COUNT_FAR_POINTER(S, f, X)                                  \
    + (ACTON_GC_IS_POINTER(S, f) &&                                          \
       ACTON_GC_FIRST_WORD(S, f) >= ACTON_GC_BITMAP_WORDS)
// Stores the descriptor of the objects of struct T into $GCdescr of the class
// struct methods, from the pointer members of the field list FIELDS, unless
// the class has a descriptor: one whose objects take forms that T does not
// show, as str and bytes, gets its own from the extension initialization of
// its module, which comes first (str_describe in builtin/str.c). Called
// before the first object of the class is allocated from the collector. If
// every pointer member lies in the first 62 words, the descriptor is a
// constant: the bitmap descriptor of the pointer members, and for a struct
// without a pointer member the bitmap descriptor that names no word. That is
// what acton_gc_descriptor makes from their bitmap, as GC_make_descriptor
// gives a length descriptor only for pointers that run from word 0, $class,
// which no field list names. It initializes a static constant, so the
// compiler computes it and emits no code for it, also with the checks of
// -fsanitize=undefined. Else acton_gc_descriptor makes it at run time, from
// that bitmap.
#define ACTON_GC_DESCRIBE(methods, T, FIELDS)                                \
    do {                                                                     \
        if ((methods)->$GCdescr != 0)                                        \
            break;                                                           \
        if ((0 FIELDS(ACTON_GC_COUNT_FAR_POINTER, 0)) == 0) {                \
            static const GC_word acton_gc_descr_ =                           \
                (0 FIELDS(ACTON_GC_BITMAP_BIT, 0)) | GC_DS_BITMAP;           \
            (methods)->$GCdescr = acton_gc_descr_;                           \
        } else {                                                             \
            GC_word acton_gc_bm_[GC_BITMAP_SIZE(T)] = {0};                   \
            FIELDS(ACTON_GC_SET_BIT, acton_gc_bm_)                           \
            (methods)->$GCdescr =                                            \
                acton_gc_descriptor(acton_gc_bm_, GC_SIZEOF_IN_PTRS(T));     \
        }                                                                    \
    } while (0)
// The descriptor of objects of nwords words whose pointer words are the bits
// of bm that are set. GC_make_descriptor makes it: a bitmap descriptor if the
// last pointer is in the first 62 words, else one of the typed mark procedure
// of the collector, whose words the write barrier checker reads too. For
// objects without a pointer, where GC_make_descriptor gives 0, it is a bitmap
// descriptor that names no word, so that no described class holds 0.
GC_descr acton_gc_descriptor(const GC_word *bm, size_t nwords);

// The table of a dict, set or flatdict is an object of the class kind, of the
// class of its size. A small table has a bitmap descriptor in its class. The
// class of a larger one holds the descriptor of a scan function, a mark
// procedure of the collector (gc/gc_mark.h), which can mark the part of the
// table that holds entries. acton_gc_scan_descriptor registers scan and gives
// the descriptor, which calls it with the table and the environment 0, which
// names every entry. Only the collector frees a table: in generational mode
// the program runs between steps of marking, while a call of the scan
// function, which reads the class and the count of the table, can wait on
// the mark stack.
GC_word acton_gc_scan_descriptor(GC_mark_proc scan);

// The layout of the entries of a table: stride words each, and bm, the bitmap
// descriptor of the pointer words of a window of per entries
struct acton_gc_entries {
    size_t stride;
    size_t per;
    GC_word bm;
};
// Entries of a hash, a key and a value, as in a flatdict
extern const struct acton_gc_entries acton_gc_hash_key_value;

// The bitmap descriptor of a table whose n entries of layout e start at word
// start, which names the pointer words of every entry, or 0 if they do not
// end within the words that a bitmap descriptor covers
GC_word acton_gc_entries_descriptor(size_t start, size_t n, const struct acton_gc_entries *e);

// The body of a scan function: pushes onto the mark stack the pointer words
// of the n entries of layout e, which start at entries in the table at addr,
// whose class holds descr, or of the range of them that env, the environment
// of the call, names. Each window of entries is one entry of the stack, with
// a bitmap descriptor, which the collector marks from as it marks from an
// object. A call pushes at most four windows. It splits a larger range into
// at most 64 equal pieces, and pushes each piece but the first as a call of
// the scan function, which another marker can take.
struct GC_ms_entry *acton_gc_scan_entries(void *addr, GC_word descr, void *entries,
                                          GC_word env, size_t n,
                                          const struct acton_gc_entries *e,
                                          struct GC_ms_entry *top,
                                          struct GC_ms_entry *lim);

int acton_sync_pause_begin(void);
void acton_sync_pause_end(void);

// The acton_gc_* functions call the collector directly, from common.c. Their
// callers see only these declarations, which state the attributes of GC_malloc
// and the other collector functions behind them.
GC_ATTR_MALLOC GC_ATTR_ALLOC_SIZE(1) void *acton_gc_malloc(size_t size);
GC_ATTR_MALLOC GC_ATTR_ALLOC_SIZE(1) void *acton_gc_malloc_atomic(size_t size);
GC_ATTR_ALLOC_SIZE(2) void *acton_gc_realloc(void* ptr, size_t size);
GC_ATTR_MALLOC GC_ATTR_CALLOC_SIZE(1, 2)
void *acton_gc_calloc(size_t count, size_t size);
void acton_gc_free(void* ptr);
GC_ATTR_MALLOC char *acton_gc_strdup(const char *s);
GC_ATTR_MALLOC char *acton_gc_strndup(const char *s, size_t n);

// Points the write barrier (wbar.h) at the collector's dirty bits right after
// GC_INIT, in incremental mode only. In ordinary mode the barrier sets no
// bits.
void acton_init_write_barrier(void);

// Memory that a C library writes pointers into by itself, such as the uv
// loops, handles and requests that libuv links together. Every read of the
// dirty bits rescans it in generational mode, so the stores need no write
// barrier. Like acton_malloc, it returns cleared memory, from the C library
// while the allocator is the C library's.
GC_ATTR_MALLOC GC_ATTR_ALLOC_SIZE(1) void *acton_malloc_rescanned(size_t size);
// Always GC memory, aligned to align, a power of two.
void *acton_gc_malloc_rescanned_aligned(size_t align, size_t size);
