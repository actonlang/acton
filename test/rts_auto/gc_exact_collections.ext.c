#include <stdio.h>
#include <string.h>
#include <unistd.h>
#include "rts/common.h"

void gc_exact_collectionsQ___ext_init__(void) {}

static _Noreturn void fail(const char *what) {
    printf("%s\n", what);
    fflush(stdout);
    _exit(1);
}

#define MAX_TARGETS 4096
// Links to the targets, in C library memory, which the collector does not
// scan
static void **links;
// The collection, in static memory, which the collector scans
static void *volatile held;

// Target n: an int of its own, from 2^40 on, where no int is in the static
// memory of the small ints. The link to it disappears when it is collected.
static B_int target(int64_t n) {
    if (n >= MAX_TARGETS)
        fail("too many targets");
    B_int t = toB_int(((int64_t)1 << 40) + n);
    links[n] = t;
    if (GC_general_register_disappearing_link(&links[n], t) != GC_SUCCESS)
        fail("no disappearing link");
    return t;
}

// An int equal to target n, but another object
static B_int same(int64_t n) {
    return toB_int(((int64_t)1 << 40) + n);
}

static void start(void) {
    if (links == NULL && (links = calloc(MAX_TARGETS, sizeof(void *))) == NULL)
        fail("no memory for the links");
}

// Zeroes 64 KiB of stack below the frame of the caller, where the function
// that made the collection left its locals, and on return the caller-saved
// registers
__attribute__((noinline, zero_call_used_regs("all-gpr")))
static void clear_dead_stack(void) {
    char area[64 * 1024];
    memset(area, 0, sizeof(area));
    // Nothing reads the area, so tell the compiler that something might
    __asm__ __volatile__("" : : "r"(area) : "memory");
}

// The numbers of the targets below n that two full collections leave.
// Inlined, so that it clears the stack below the frame of its caller, where
// the function that made the collection left its locals.
__attribute__((always_inline))
static inline B_list survivors(int64_t n) {
    clear_dead_stack();
    GC_gcollect();
    GC_gcollect();
    B_list res = B_listD_new(0);
    B_SequenceD_list wit = B_SequenceD_listG_witness;
    for (int64_t i = 0; i < n; i++) {
        if (links[i] != NULL) {
            GC_unregister_disappearing_link(&links[i]);
            links[i] = NULL;
            wit->$class->append(wit, res, toB_int(i));
        }
    }
    held = NULL;
    return res;
}

static B_Hashable ints(void) {
    return (B_Hashable)B_HashableD_intG_witness;
}

// Replaces the word of table, an object of the collector, that holds hash
// with the address of target n
static void hash_to_target(void *table, uint64_t hash, int64_t n) {
    GC_word *words = table;
    size_t nwords = GC_size(table) / sizeof(GC_word);
    GC_word *found = NULL;
    for (size_t w = 0; w < nwords; w++) {
        if (words[w] == hash) {
            if (found != NULL)
                fail("two words hold a hash");
            found = &words[w];
        }
    }
    if (found == NULL)
        fail("no word holds a hash");
    *found = (GC_word)target(n);
}

// Every make_ function below makes a collection with targets in it, from a
// frame of its own, below the frame of the caller. On return the
// caller-saved registers are zeroed.

static B_list list_of_targets(int64_t n) {
    B_list lst = B_listD_new(n);
    B_SequenceD_list wit = B_SequenceD_listG_witness;
    for (int64_t i = 0; i < n; i++)
        wit->$class->append(wit, lst, target(i));
    return lst;
}

// del lst[1:7:2] moves 2, 4, 6 and 7 down and leaves 5 in the slot past the
// end
__attribute__((noinline, zero_call_used_regs("all-gpr")))
static void make_list_delslice(void) {
    B_list lst = list_of_targets(8);
    held = lst;
    B_list_base_delslice(lst, B_sliceG_new(toB_int(1), toB_int(7), toB_int(2)));
}

B_list gc_exact_collectionsQ_list_delslice(void) {
    start();
    make_list_delslice();
    return survivors(8);
}

// lst[2:6] = [] moves 6 and 7 down and leaves 4 and 5 in the slots past the
// end
__attribute__((noinline, zero_call_used_regs("all-gpr")))
static void make_list_setslice(void) {
    B_list lst = list_of_targets(8);
    held = lst;
    B_list_base_setslice(lst, NULL, B_sliceG_new(toB_int(2), toB_int(6), NULL), NULL);
}

B_list gc_exact_collectionsQ_list_setslice(void) {
    start();
    make_list_setslice();
    return survivors(8);
}

// A distinct witness with the same methods keeps the boxed layout, including
// the stored hashes. Only the builtin witness selects compact entries.
static B_Hashable dict_witness(bool compact) {
    if (compact)
        return ints();
    static struct B_HashableD_int boxed;
    boxed = *B_HashableD_intG_witness;
    return (B_Hashable)&boxed;
}

// Key 2 i and value 2 i + 1. Only a boxed entry retains the key object.
static B_dict dict_of_targets(int64_t n, bool compact) {
    B_dict d = B_dictG_new(dict_witness(compact), NULL, NULL);
    for (int64_t i = 0; i < n; i++)
        B_dictD_setitem(d, target(2 * i), target(2 * i + 1));
    return d;
}

// Pops entries 2 and 5, by keys equal to theirs
__attribute__((noinline, zero_call_used_regs("all-gpr")))
static void make_dict_pop(bool compact) {
    B_dict d = dict_of_targets(8, compact);
    held = d;
    B_dict_base_pop((B_dict_base)d, same(4), B_None);
    B_dict_base_pop((B_dict_base)d, same(10), B_None);
}

B_list gc_exact_collectionsQ_dict_pop(bool compact) {
    start();
    make_dict_pop(compact);
    return survivors(16);
}

// Pop the last two entries. Their slots lie beyond the new entry count.
__attribute__((noinline, zero_call_used_regs("all-gpr")))
static void make_dict_popitem(bool compact) {
    B_dict d = dict_of_targets(4, compact);
    held = d;
    B_MappingD_dictD_popitem(NULL, d);
    B_MappingD_dictD_popitem(NULL, d);
}

B_list gc_exact_collectionsQ_dict_popitem(bool compact) {
    start();
    make_dict_popitem(compact);
    return survivors(8);
}

// n entries of key i and value target i, whose hashes become the addresses
// of targets n to 2n - 1
__attribute__((noinline, zero_call_used_regs("all-gpr")))
static void make_dict_hash(int64_t n) {
    B_dict d = B_dictG_new(dict_witness(false), NULL, NULL);
    for (int64_t i = 0; i < n; i++)
        B_dictD_setitem(d, toB_int(i), target(i));
    for (int64_t i = 0; i < n; i++)
        hash_to_target(d->table, B_hash(d->hashwit, toB_int(i)), n + i);
    held = d;
}

B_list gc_exact_collectionsQ_dict_hash(int64_t n) {
    start();
    make_dict_hash(n);
    return survivors(2 * n);
}

// A compact entry holds the address of target n + i as an integer key
// and target i as the value. Only the latter should keep a target alive.
__attribute__((noinline, zero_call_used_regs("all-gpr")))
static void make_dict_raw_keys(int64_t n) {
    B_dict d = B_dictG_new(ints(), NULL, NULL);
    for (int64_t i = 0; i < n; i++) {
        int64_t key = (int64_t)(uintptr_t)target(n + i);
        B_dict_i64_setitem(d, key, target(i));
    }
    held = d;
}

B_list gc_exact_collectionsQ_dict_raw_keys(int64_t n) {
    start();
    make_dict_raw_keys(n);
    return survivors(2 * n);
}

// n elements, targets 0 to n - 1, whose hashes become the addresses of
// targets n to 2n - 1
__attribute__((noinline, zero_call_used_regs("all-gpr")))
static void make_set_hash(int64_t n) {
    B_set s = B_setG_new(ints(), NULL, NULL);
    for (int64_t i = 0; i < n; i++)
        B_set_add(s, target(i));
    for (int64_t i = 0; i < n; i++)
        hash_to_target(s->table, B_hash(ints(), same(i)), n + i);
    held = s;
}

B_list gc_exact_collectionsQ_set_hash(int64_t n) {
    start();
    make_set_hash(n);
    return survivors(2 * n);
}

// n entries of key i and value target i, whose hashes become the addresses
// of targets n to 2n - 1
__attribute__((noinline, zero_call_used_regs("all-gpr")))
static void make_flatdict_hash(int64_t n) {
    B_flatdict d = B_flatdictG_new(ints(), NULL, NULL);
    for (int64_t i = 0; i < n; i++)
        B_flatdict_setitem(d, toB_int(i), target(i));
    for (int64_t i = 0; i < n; i++)
        hash_to_target(d->table, B_hash(ints(), toB_int(i)), n + i);
    held = d;
}

B_list gc_exact_collectionsQ_flatdict_hash(int64_t n) {
    start();
    make_flatdict_hash(n);
    return survivors(2 * n);
}

// Tables of many windows of entries: 1000 entries, and every third one
// deleted, by a key equal to its own

__attribute__((noinline, zero_call_used_regs("all-gpr")))
static void make_dict_large(bool compact) {
    B_dict d = dict_of_targets(1000, compact);
    held = d;
    for (int64_t i = 0; i < 1000; i += 3)
        B_dict_base_pop((B_dict_base)d, same(2 * i), B_None);
}

B_list gc_exact_collectionsQ_dict_large(bool compact) {
    start();
    make_dict_large(compact);
    return survivors(2000);
}

__attribute__((noinline, zero_call_used_regs("all-gpr")))
static void make_set_large(void) {
    B_set s = B_setG_new(ints(), NULL, NULL);
    held = s;
    for (int64_t i = 0; i < 1000; i++)
        B_set_add(s, target(i));
    for (int64_t i = 0; i < 1000; i += 3)
        B_set_discard(s, same(i));
}

B_list gc_exact_collectionsQ_set_large(void) {
    start();
    make_set_large();
    return survivors(1000);
}

__attribute__((noinline, zero_call_used_regs("all-gpr")))
static void make_flatdict_large(void) {
    B_flatdict d = B_flatdictG_new(ints(), NULL, NULL);
    held = d;
    for (int64_t i = 0; i < 1000; i++)
        B_flatdict_setitem(d, target(2 * i), target(2 * i + 1));
    for (int64_t i = 0; i < 1000; i += 3)
        B_flatdict_delitem(d, same(2 * i));
}

B_list gc_exact_collectionsQ_flatdict_large(void) {
    start();
    make_flatdict_large();
    return survivors(2000);
}
