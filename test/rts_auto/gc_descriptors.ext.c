#include <inttypes.h>
#include <stdio.h>
#include <string.h>
#include <unistd.h>
#include "rts/common.h"
#include <gc/gc_mark.h>

// The kinds that the field lists give: pointer-free without a pointer
// member, normal when every word after $class is a pointer, count kind
// ACTON_GC_CLASS_KIND + p when the pointer words are words 1 to p, else the
// class kind
_Static_assert(gc_descriptorsQ_PointG_GCKIND == GC_I_PTRFREE, "Point");
_Static_assert(gc_descriptorsQ_PairG_GCKIND == GC_I_NORMAL, "Pair");
_Static_assert(gc_descriptorsQ_FlagsG_GCKIND == GC_I_NORMAL, "Flags");
_Static_assert(gc_descriptorsQ_ScalarsG_GCKIND == ACTON_GC_CLASS_KIND + 1, "Scalars");
_Static_assert(gc_descriptorsQ_FixedG_GCKIND == ACTON_GC_CLASS_KIND + 1, "Fixed");
_Static_assert(gc_descriptorsQ_HolderG_GCKIND == ACTON_GC_CLASS_KIND + 1, "Holder");
_Static_assert(gc_descriptorsQ_IntHolderG_GCKIND == ACTON_GC_CLASS_KIND, "IntHolder");
_Static_assert(gc_descriptorsQ_OptHolderG_GCKIND == ACTON_GC_CLASS_KIND + 1, "OptHolder");
_Static_assert(gc_descriptorsQ_FaultG_GCKIND == ACTON_GC_CLASS_KIND + 2, "Fault");
_Static_assert(gc_descriptorsQ_CounterG_GCKIND == ACTON_GC_CLASS_KIND, "Counter");
_Static_assert(gc_descriptorsQ_WideG_GCKIND == ACTON_GC_CLASS_KIND, "Wide");

void gc_descriptorsQ___ext_init__(void) {}

static _Noreturn void fail(void) {
    fflush(stdout);
    _exit(1);
}

static void append(B_list words, int64_t w) {
    B_SequenceD_list wit = B_SequenceD_listG_witness;
    wit->$class->append(wit, words, toB_int(w));
}

// The index of the mark procedure of a procedure descriptor
static GC_word proc_index(GC_word d) {
    return (d >> GC_DS_TAG_BITS) & (GC_MAX_MARK_PROCS - 1);
}

// The index of the typed mark procedure of the collector, from the
// descriptor that GC_make_descriptor makes for objects of 64 words with a
// pointer in the last word only, past the words of a bitmap descriptor
static GC_word typed_mark_proc(void) {
    static GC_word typed = GC_MAX_MARK_PROCS;
    if (typed == GC_MAX_MARK_PROCS) {
        GC_word bm[1] = {0};
        GC_set_bit(bm, 63);
        GC_descr d = GC_make_descriptor(bm, 64);
        if ((d & GC_DS_TAGS) != GC_DS_PROC) {
            printf("GC_make_descriptor makes 0x%" PRIx64 " for a pointer at word 63\n", (uint64_t)d);
            fail();
        }
        typed = proc_index(d);
    }
    return typed;
}

// Whether d is a descriptor that ACTON_GC_DESCRIBE makes: a bitmap, whose
// most significant bit is that of word 0, $class, which no field list names,
// or a descriptor of the typed mark procedure of the collector
static bool described(GC_word d) {
    switch (d & GC_DS_TAGS) {
    case GC_DS_BITMAP:
        return (d >> 63) == 0;
    case GC_DS_PROC:
        return proc_index(d) == typed_mark_proc();
    default:
        return false;
    }
}

static void check_class(const struct $SuperG_class *cls, const char *what) {
    if (!described(cls->$GCdescr)) {
        printf("%s %s holds the descriptor 0x%" PRIx64 "\n",
               what, cls->$name, (uint64_t)cls->$GCdescr);
        fail();
    }
}

int64_t gc_descriptorsQ_check_registry(void) {
    int64_t n = 0;
    for (int64_t id = 0; id < G_methods->length; id++) {
        const struct $SuperG_class *cls = G_methods->data[id];
        if (cls != NULL) {
            check_class(cls, "the registered class");
            n++;
        }
    }
    check_class(&ConstructionContextG_methods, "the class of the RTS");
    return n;
}

// The words that a bitmap descriptor names, the bits from the most
// significant one on, which is that of word 0. None for a descriptor of the
// typed mark procedure.
B_list gc_descriptorsQ_named_words($WORD o) {
    GC_word d = ((B_value)o)->$class->$GCdescr;
    if ((d & GC_DS_TAGS) != GC_DS_BITMAP)
        return B_None;
    B_list words = B_listD_new(0);
    for (int w = 0; w < 62; w++)
        if ((d >> (63 - w)) & 1)
            append(words, w);
    return words;
}

#define MAX_WORDS 256
// Links to the objects of the words, in C library memory, which the
// collector does not scan
static void **links;
// The object of the class kind, in static memory, which the collector scans
static void *volatile held;

// Makes the object of the class kind, of nwords words, with methods in
// $class and in every other word the address of a new object of its own, in
// a frame of its own, below the frame of the caller. On return the
// caller-saved registers are zeroed.
__attribute__((noinline, zero_call_used_regs("all-gpr")))
static void make_held(const void *methods, size_t nwords) {
    void **obj = acton_new(nwords * sizeof(void *), methods, ACTON_GC_CLASS_KIND);
    for (size_t w = 1; w < nwords; w++) {
        void *target = GC_malloc_atomic(sizeof(void *));
        links[w] = target;
        if (GC_general_register_disappearing_link(&links[w], target) != GC_SUCCESS) {
            printf("no disappearing link to %p\n", target);
            fail();
        }
        obj[w] = target;
    }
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

B_list gc_descriptorsQ_scanned_words($WORD o) {
    size_t nwords = GC_size(o) / sizeof(void *);
    if (nwords > MAX_WORDS) {
        printf("an object of %zu words\n", nwords);
        fail();
    }
    if (links == NULL && (links = calloc(MAX_WORDS, sizeof(void *))) == NULL) {
        printf("no memory for the links\n");
        fail();
    }
    make_held(((B_value)o)->$class, nwords);
    clear_dead_stack();
    GC_gcollect();
    GC_gcollect();
    B_list words = B_listD_new(0);
    for (size_t w = 1; w < nwords; w++) {
        if (links[w] != NULL) {
            GC_unregister_disappearing_link(&links[w]);
            links[w] = NULL;
            append(words, w);
        }
    }
    held = NULL;
    return words;
}
