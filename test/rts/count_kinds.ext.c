#include <stdio.h>
#include <string.h>
#include <unistd.h>
#include "rts/common.h"

// The kinds that the field lists give, which the C compiler computes
_Static_assert(count_kindsQ_Words1G_GCKIND == ACTON_GC_CLASS_KIND + 1, "Words1");
_Static_assert(count_kindsQ_Words2G_GCKIND == ACTON_GC_CLASS_KIND + 2, "Words2");
_Static_assert(count_kindsQ_Words3G_GCKIND == ACTON_GC_CLASS_KIND + 3, "Words3");
_Static_assert(count_kindsQ_Words4G_GCKIND == ACTON_GC_CLASS_KIND + 4, "Words4");
_Static_assert(count_kindsQ_Words5G_GCKIND == ACTON_GC_CLASS_KIND + 5, "Words5");
_Static_assert(count_kindsQ_Words6G_GCKIND == ACTON_GC_CLASS_KIND + 6, "Words6");
_Static_assert(count_kindsQ_Words7G_GCKIND == ACTON_GC_CLASS_KIND + 7, "Words7");
_Static_assert(count_kindsQ_Words1SubG_GCKIND == ACTON_GC_CLASS_KIND + 1, "Words1Sub");
_Static_assert(count_kindsQ_FaultG_GCKIND == ACTON_GC_CLASS_KIND + 2, "Fault");
_Static_assert(count_kindsQ_Words8G_GCKIND == ACTON_GC_CLASS_KIND, "Words8");
_Static_assert(count_kindsQ_Words13G_GCKIND == ACTON_GC_CLASS_KIND + 2, "Words13");
_Static_assert(count_kindsQ_Word2G_GCKIND == ACTON_GC_CLASS_KIND + 1, "Word2");
_Static_assert(count_kindsQ_Words1PtrSubG_GCKIND == ACTON_GC_CLASS_KIND, "Words1PtrSub");
_Static_assert(count_kindsQ_PointersG_GCKIND == GC_I_NORMAL, "Pointers");
_Static_assert(count_kindsQ_Pointers9G_GCKIND == GC_I_NORMAL, "Pointers9");
_Static_assert(count_kindsQ_ScalarsG_GCKIND == GC_I_PTRFREE, "Scalars");
_Static_assert(count_kindsQ_EmptyG_GCKIND == GC_I_PTRFREE, "Empty");

// The kinds of the objects that Zig code makes by their structs, which
// count_kinds.act checks, are those that their field lists give, by which C
// code, $NEW and $DNEW make them
#define KIND(C) ACTON_GC_KIND(struct C, C##G_GCFIELDS)
_Static_assert(KIND(B_ilist) == ACTON_GC_CLASS_KIND + 2, "ilist");
_Static_assert(KIND(B_idict) == ACTON_GC_CLASS_KIND + 2, "idict");
_Static_assert(KIND(B_iset) == ACTON_GC_CLASS_KIND + 2, "iset");
_Static_assert(KIND(B_IteratorD_ilist) == ACTON_GC_CLASS_KIND + 1, "iterator of an ilist");
_Static_assert(KIND(B_IteratorD_idict) == ACTON_GC_CLASS_KIND + 1, "iterator of an idict");
_Static_assert(KIND(B_IteratorD_iset) == ACTON_GC_CLASS_KIND + 1, "iterator of an iset");
_Static_assert(KIND(B_dict) == ACTON_GC_CLASS_KIND + 2, "dict");
_Static_assert(KIND(B_set) == ACTON_GC_CLASS_KIND + 2, "set");
_Static_assert(KIND(B_IteratorD_dict) == ACTON_GC_CLASS_KIND + 2, "iterator of the keys of a dict");
_Static_assert(KIND(B_IteratorD_dict_values) == ACTON_GC_CLASS_KIND + 2,
               "iterator of the values of a dict");
_Static_assert(KIND(B_IteratorD_dict_items) == ACTON_GC_CLASS_KIND + 2,
               "iterator of the items of a dict");
_Static_assert(KIND(B_IteratorD_set) == ACTON_GC_CLASS_KIND + 1, "iterator of a set");

// The kinds of the bytearrays, lists, flatdicts and iterators of lists that
// str.c, list.c and flatdict.c make by these field lists. The iterator of a
// flatdict has its struct and field list in flatdict.c, and count_kinds.act
// checks its kind.
_Static_assert(KIND(B_list) == ACTON_GC_CLASS_KIND + 1, "list");
_Static_assert(KIND(B_flatdict) == ACTON_GC_CLASS_KIND + 2, "flatdict");
_Static_assert(KIND(B_IteratorD_list) == ACTON_GC_CLASS_KIND + 2, "iterator of a list");
_Static_assert(KIND(B_bytearray) == ACTON_GC_CLASS_KIND + 1, "bytearray");

// Layouts that no class above has. Word 65 is 64 words after word 1, so a
// rule that took word numbers modulo 64 would take it for word 1.
typedef void *P;
// Scalars in word 1 and in words 4 to 64, pointers in words 2, 3 and 65
struct Words23And65 { void *c; int64_t s; P a, b; int64_t pad[61]; P far; };
#define Words23And65G_GCFIELDS(F, X) F(struct Words23And65, s, X) F(struct Words23And65, a, X) \
    F(struct Words23And65, b, X) F(struct Words23And65, pad, X) F(struct Words23And65, far, X)
_Static_assert(offsetof(struct Words23And65, far) == 65 * sizeof(GC_word), "far in word 65");
_Static_assert(ACTON_GC_KIND(struct Words23And65, Words23And65G_GCFIELDS) == ACTON_GC_CLASS_KIND,
               "Words23And65");
// Pointers in words 1 and 65, scalars in words 2 to 64
struct Words1And65 { void *c; P a; int64_t pad[63]; P far; };
#define Words1And65G_GCFIELDS(F, X) F(struct Words1And65, a, X) F(struct Words1And65, pad, X) \
    F(struct Words1And65, far, X)
_Static_assert(offsetof(struct Words1And65, far) == 65 * sizeof(GC_word), "far in word 65");
_Static_assert(ACTON_GC_KIND(struct Words1And65, Words1And65G_GCFIELDS) == ACTON_GC_CLASS_KIND,
               "Words1And65");
// An atomic pointer in word 1 and a scalar
struct AtomicWord1 { void *c; _Atomic(P) a; int64_t s; };
#define AtomicWord1G_GCFIELDS(F, X) F(struct AtomicWord1, a, X) F(struct AtomicWord1, s, X)
_Static_assert(ACTON_GC_KIND(struct AtomicWord1, AtomicWord1G_GCFIELDS) == ACTON_GC_CLASS_KIND + 1,
               "AtomicWord1");

void count_kindsQ___ext_init__(void) {}

static _Noreturn void fail(void) {
    fflush(stdout);
    _exit(1);
}

int64_t count_kindsQ_kind_of($WORD o) {
    return GC_get_kind_and_size(o, NULL);
}

int64_t count_kindsQ_tree_kind(B_ilist il) {
    if (il->data != NULL) {
        printf("an ilist that is not a tree\n");
        fail();
    }
    return GC_get_kind_and_size(il->part, NULL);
}

// str.c defines these, and no header declares them
B_bytearray actBytearrayFromCStringNoCopy(char *str);
B_bytearray actBytearrayFromCStringLengthNoCopy(char *str, int64_t length);

// The strings are pointer-free memory of the collector, which the
// bytearrays keep
static char *ab(void) {
    char *s = acton_malloc_atomic(3);
    memcpy(s, "ab", 3);
    return s;
}

B_bytearray count_kindsQ_c_bytearray(void) {
    return actBytearrayFromCStringNoCopy(ab());
}

B_bytearray count_kindsQ_c_bytearray_length(void) {
    return actBytearrayFromCStringLengthNoCopy(ab(), 2);
}

static void append(B_list words, int64_t w) {
    B_SequenceD_list wit = B_SequenceD_listG_witness;
    wit->$class->append(wit, words, toB_int(w));
}

#define NWORDS 10
// Links to the objects of the words, in C library memory, which the
// collector does not scan
static void **links;
// The object of the count kind, in static memory, which the collector scans
static void *volatile held;

// Makes the object of count kind kind, of NWORDS words, with methods in
// $class and in every other word the address of a new object of its own, in
// a frame of its own, below the frame of the caller. The new objects are
// made first, so that a collection that the allocation of the object runs
// finds it new, with no store to an object that the collection marked. On
// return the caller-saved registers are zeroed, the vector registers too,
// which a vectorized copy of the addresses uses.
__attribute__((noinline, zero_call_used_regs("all")))
static void make_held(const void *methods, int kind) {
    void *targets[NWORDS];
    for (size_t w = 1; w < NWORDS; w++) {
        targets[w] = GC_malloc_atomic(sizeof(void *));
        links[w] = targets[w];
        if (GC_general_register_disappearing_link(&links[w], targets[w]) != GC_SUCCESS) {
            printf("no disappearing link to %p\n", targets[w]);
            fail();
        }
    }
    void **obj = acton_malloc_count(NWORDS * sizeof(void *), kind);
    obj[0] = (void *)methods;
    for (size_t w = 1; w < NWORDS; w++)
        obj[w] = targets[w];
    held = obj;
}

// Zeroes 64 KiB of stack below the frame of the caller, where calls that
// returned left their locals, and on return the caller-saved registers
__attribute__((noinline, zero_call_used_regs("all-gpr")))
static void clear_dead_stack(void) {
    char area[64 * 1024];
    memset(area, 0, sizeof(area));
    // Nothing reads the area, so tell the compiler that something might
    __asm__ __volatile__("" : : "r"(area) : "memory");
}

B_list count_kindsQ_scanned_words($WORD o) {
    int kind = GC_get_kind_and_size(o, NULL);
    if (!ACTON_GC_IS_COUNT_KIND(kind)) {
        printf("an object of kind %d, which is not a count kind\n", kind);
        fail();
    }
    if (links == NULL && (links = calloc(NWORDS, sizeof(void *))) == NULL) {
        printf("no memory for the links\n");
        fail();
    }
    make_held(((B_value)o)->$class, kind);
    clear_dead_stack();
    GC_gcollect();
    GC_gcollect();
    B_list words = B_listD_new(0);
    for (size_t w = 1; w < NWORDS; w++) {
        if (links[w] != NULL) {
            GC_unregister_disappearing_link(&links[w]);
            links[w] = NULL;
            append(words, w);
        }
    }
    held = NULL;
    return words;
}
