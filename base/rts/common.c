#include <stdlib.h>
#include <stdbool.h>
#include <errno.h>

#ifdef __linux__
#include <dlfcn.h>
#endif

#include <tlsuv/tlsuv.h>

#include "rts/common.h"
#include <acton_gc_config.h>
#include <stdio.h>
#include <gc/gc_mark.h>

#if defined(_WIN32) || defined(_WIN64)

#include <math.h>

// strndup() is not available on Windows
char *strndup( const char *s1, size_t n)
{
    char *copy= (char*)malloc( n+1 );
    memcpy( copy, s1, n );
    copy[n] = 0;
    return copy;
};
#endif

static void *acton_calloc1(size_t size);

acton__allocator_t acton__allocator = {
    acton_calloc1,
    malloc,
    malloc,
    realloc,
    calloc,
    free,
    strdup,
    strndup
};

// Whether the allocator table holds other functions than the collector's,
// as while modules initialize. acton_replace_allocator sets it.
// acton_malloc_class, the acton_malloc_count functions and
// acton_malloc_rescanned test it: one load and one branch, where a comparison
// of the table's calloc with GC_calloc loads two addresses and compares them.
static bool acton_alloc_libc = true;

// Cleared memory from the calloc of the table, for acton_malloc while the
// table does not hold the collector's functions
static void *acton_calloc1(size_t size) {
    return acton__allocator.calloc(1, size);
}

void acton_noop_free(void *ptr) {
}

void *GC_calloc(size_t count, size_t size) {
    return GC_malloc(count*size);
}

static void *uv_gc_malloc(size_t size) {
    return GC_malloc_uncollectable(size);
}
static void *uv_gc_calloc(size_t count, size_t size) {
    return GC_malloc_uncollectable(count * size);
}

// The collector's dirty bits in incremental mode, set by
// acton_init_write_barrier(). The RTS calls it right after GC_INIT, before it
// allocates a GC object, starts a thread or initializes a module, so no
// barrier runs before it. NULL in ordinary mode.
volatile uintptr_t *acton_gc_dirty_bits = NULL;

// Called after GC_INIT, before any thread but the main one runs. The
// collector's table is at the same address for the life of the process. The
// collector reads the bits only in incremental mode, which GC_INIT chooses
// (the generational mode of the RTS, or GC_ENABLE_INCREMENTAL set by hand),
// and nothing changes the mode afterwards. In ordinary mode the barrier gets
// no table and sets no bits.
void acton_init_write_barrier(void) {
    unsigned log_block = 0, log_entries = 0;
    volatile GC_word *bits = GC_get_dirty_bits(&log_block, &log_entries);
    if (bits == NULL) {
        fprintf(stderr, "Acton RTS: the write barrier needs a collector built with the manual dirty-bit mode\n");
        exit(1);
    }
    if (log_block != ACTON_GC_LOG_BLOCK || log_entries != ACTON_GC_LOG_PHT) {
        fprintf(stderr, "Acton RTS: the write barrier was built for GC blocks of 2^%u bytes and 2^%u dirty bits, the collector has 2^%u and 2^%u\n",
                (unsigned)ACTON_GC_LOG_BLOCK, (unsigned)ACTON_GC_LOG_PHT,
                log_block, log_entries);
        exit(1);
    }
    if (GC_is_incremental_mode())
        acton_gc_dirty_bits = (volatile uintptr_t *)bits;
}

#ifdef ACTON_WBAR_DEBUG
void acton_wbar_check(const void *obj, const void *slot) {
    void *base = GC_base((void *)slot);
    if (obj != NULL && base != NULL && base != obj) {
        fprintf(stderr, "Acton RTS: write barrier for slot %p names object %p, the slot is in %p\n",
                slot, obj, base);
        abort();
    }
}
#endif

// The class kind (ACTON_GC_CLASS_KIND): the collector reads the descriptor
// of an object at byte 8, $GCdescr, of the class struct that the first word
// of the object points to, a negative per-object descriptor (gc/gc_mark.h).
// The first word of a free object links it to the next free object, whose
// word at byte 8 the collector keeps cleared, and the first word of a new
// object is NULL until acton_new or acton_new_gc stores $class: both read as
// nothing to scan. Made before any other kind, so that it is kind 4. Every
// message and every actor is an object of the kind, so the kind needs
// thread-local free lists, without which each of its allocations would take
// the allocator lock. It has them: it is the kind that GC_malloc_client_kind
// allocates (below), and the build of the collector refuses a tl_client_kind
// that is not below thread_freelists_kinds. Without thread-local allocation
// every kind allocates like the normal kind.
static void acton_init_class_kind(void) {
    GC_word descr = (GC_word)(-(GC_signed_word)8 - GC_INDIR_PER_OBJ_BIAS) | GC_DS_PER_OBJECT;
    unsigned kind = GC_new_kind(GC_new_free_list(), descr, 0, 1);
    if (kind != ACTON_GC_CLASS_KIND) {
        fprintf(stderr, "Acton RTS: the collector numbered the class kind %u, not %d, as a kind was made before it\n",
                kind, ACTON_GC_CLASS_KIND);
        exit(1);
    }
}

// GC_malloc_client_kind allocates the client kind that the collector is
// built for (gc_tl_client_kind in base/build.zig), with the kind as a
// constant, as GC_malloc allocates the normal kind
_Static_assert(ACTON_GC_TL_CLIENT_KIND == ACTON_GC_CLASS_KIND,
               "GC_malloc_client_kind must allocate the class kind: gc_tl_client_kind in base/build.zig");

// While modules initialize, acton_alloc_libc is set and the memory comes
// from the C library's calloc, as for acton_malloc. Otherwise the call of the
// collector is a tail call, which needs no frame, on the path that the branch
// hint makes the straight one. Both calls pass size in the register it came
// in.
void *acton_malloc_class(size_t size) {
    if (__builtin_expect(acton_alloc_libc, 0))
        return acton__allocator.malloc_cleared(size);
    return GC_malloc_client_kind(size);
}

// The count kinds (ACTON_GC_FIRST_COUNT_KIND to ACTON_GC_LAST_COUNT_KIND in
// rts/common.h): kind ACTON_GC_CLASS_KIND + p has the bitmap descriptor of
// words 1 to p, bits 62 down to 63 - p, as word w is bit 63 - w. Their
// objects are cleared, as acton_new gives them. Made right after the class
// kind, so that they are kinds 5 to 11.
static void acton_init_count_kinds(void) {
    for (int p = 1; p <= ACTON_GC_COUNT_KINDS; p++) {
        GC_word words = (((GC_word)1 << p) - 1) << (63 - p);
        unsigned kind = GC_new_kind(GC_new_free_list(), words | GC_DS_BITMAP, 0, 1);
        if (kind != (unsigned)(ACTON_GC_CLASS_KIND + p)) {
            fprintf(stderr, "Acton RTS: the collector numbered count kind %d %u, not %d\n",
                    p, kind, ACTON_GC_CLASS_KIND + p);
            exit(1);
        }
    }
}

// The kinds below thread_freelists_kinds (base/build.zig) have thread-local
// free lists, from which they allocate without the allocator lock: the
// predefined kinds, the class kind and the count kinds. Without threads the
// build passes 0, the collector's default.
_Static_assert(ACTON_GC_THREAD_FREELISTS_KINDS ==
               (ACTON_GC_THREADS ? ACTON_GC_LAST_COUNT_KIND + 1 : 0),
               "thread_freelists_kinds in base/build.zig must be the last count kind + 1");

// GC_malloc_client_kind1 to GC_malloc_client_kind7 allocate the seven kinds
// after the client kind, each with its kind as a constant, as
// GC_malloc_client_kind allocates the client kind, which is the class kind
// (above). The count kinds must be those seven kinds.
_Static_assert(ACTON_GC_TL_CLIENT_KIND + 1 == ACTON_GC_FIRST_COUNT_KIND &&
               ACTON_GC_TL_CLIENT_KIND + 7 == ACTON_GC_LAST_COUNT_KIND,
               "GC_malloc_client_kind1 to GC_malloc_client_kind7 must allocate the count kinds");

// As acton_malloc_class, for count kind ACTON_GC_CLASS_KIND + 1 to
// ACTON_GC_CLASS_KIND + 7, with the memory from GC_malloc_client_kind1 to
// GC_malloc_client_kind7
void *acton_malloc_count1(size_t size) {
    if (__builtin_expect(acton_alloc_libc, 0))
        return acton__allocator.malloc_cleared(size);
    return GC_malloc_client_kind1(size);
}

void *acton_malloc_count2(size_t size) {
    if (__builtin_expect(acton_alloc_libc, 0))
        return acton__allocator.malloc_cleared(size);
    return GC_malloc_client_kind2(size);
}

void *acton_malloc_count3(size_t size) {
    if (__builtin_expect(acton_alloc_libc, 0))
        return acton__allocator.malloc_cleared(size);
    return GC_malloc_client_kind3(size);
}

void *acton_malloc_count4(size_t size) {
    if (__builtin_expect(acton_alloc_libc, 0))
        return acton__allocator.malloc_cleared(size);
    return GC_malloc_client_kind4(size);
}

void *acton_malloc_count5(size_t size) {
    if (__builtin_expect(acton_alloc_libc, 0))
        return acton__allocator.malloc_cleared(size);
    return GC_malloc_client_kind5(size);
}

void *acton_malloc_count6(size_t size) {
    if (__builtin_expect(acton_alloc_libc, 0))
        return acton__allocator.malloc_cleared(size);
    return GC_malloc_client_kind6(size);
}

void *acton_malloc_count7(size_t size) {
    if (__builtin_expect(acton_alloc_libc, 0))
        return acton__allocator.malloc_cleared(size);
    return GC_malloc_client_kind7(size);
}

// As acton_malloc_class, from count kind kind, which the collector reads from
// its argument
void *acton_malloc_count(size_t size, int kind) {
    if (__builtin_expect(acton_alloc_libc, 0))
        return acton__allocator.malloc_cleared(size);
    return GC_malloc_kind(size, kind);
}

GC_descr acton_gc_descriptor(const GC_word *bm, size_t nwords) {
    GC_descr d = GC_make_descriptor(bm, nwords);
    return d != 0 ? d : GC_DS_BITMAP;
}

GC_word acton_gc_scan_descriptor(GC_mark_proc scan) {
    return GC_MAKE_PROC(GC_new_proc(scan), 0);
}

// The bit of word 0 is the most significant one. A bitmap descriptor covers
// 62 words, so a window is 20 entries of 3 words, with the pointers in words
// 1 and 2 of each.
const struct acton_gc_entries acton_gc_hash_key_value = {3, 20, 0x6db6db6db6db6db0};

GC_word acton_gc_entries_descriptor(size_t start, size_t n, const struct acton_gc_entries *e) {
    if (n > e->per || start > 8 * sizeof(GC_word) - GC_DS_TAG_BITS - e->stride * n)
        return 0;
    // The bits of the first n entries of a window, moved to word start
    return (e->bm & ~(~(GC_word)0 >> (e->stride * n))) >> start | GC_DS_BITMAP;
}

// A call pushes at most 2^ACTON_GC_SCAN_LOG_WINDOWS windows, about the 2 KiB
// down to which parallel marking splits a large object, and splits a larger
// range into at most 2^ACTON_GC_SCAN_LOG_PIECES pieces
#define ACTON_GC_SCAN_LOG_WINDOWS 2
#define ACTON_GC_SCAN_LOG_PIECES 6

struct GC_ms_entry *acton_gc_scan_entries(void *addr, GC_word descr, void *entries,
                                          GC_word env, size_t n,
                                          const struct acton_gc_entries *e,
                                          struct GC_ms_entry *top,
                                          struct GC_ms_entry *lim) {
    // The windows of the table, the last of which can end early
    size_t windows = (n + e->per - 1) / e->per;
    // The range of 2^k windows from lo, which can end past the table, also
    // because the table can shrink between calls
    size_t lo = 0;
    size_t k = windows > 1 ? (size_t)(64 - __builtin_clzll(windows - 1)) : 0;
    if (env != 0) {
        lo = env >> 6;
        k = (env & 63) - 1;
    }
    if (lo >= windows)
        return top;
    // Splits the range into equal pieces of 2^step windows, down to the
    // windows of one call. Every piece but the first goes on the stack as a
    // call of the scan function, which another marker can take, the last
    // first, and the first is split in turn. A marker takes up to six calls
    // at a time from the shared stack, but a large object alone, so the
    // pieces are equal: halves of halves would give most of a table to one
    // marker. The collector calls a mark procedure with at least one free
    // entry on the stack, and GC_ms_push_obj_descr handles an overflow.
    while (k > ACTON_GC_SCAN_LOG_WINDOWS) {
        size_t step = k - ACTON_GC_SCAN_LOG_WINDOWS > ACTON_GC_SCAN_LOG_PIECES
                          ? k - ACTON_GC_SCAN_LOG_PIECES : ACTON_GC_SCAN_LOG_WINDOWS;
        for (size_t j = ((size_t)1 << (k - step)) - 1; j >= 1; j--) {
            size_t piece = lo + (j << step);
            if (piece < windows) {
                // The environment of a procedure descriptor is in the bits
                // above the index of the procedure
                GC_word range = (GC_word)piece << 6 | (GC_word)(step + 1);
                top = GC_ms_push_obj_descr(addr, descr + (range << (GC_LOG_MAX_MARK_PROCS + GC_DS_TAG_BITS)),
                                           top, lim);
            }
        }
        k = step;
    }
    size_t hi = lo + ((size_t)1 << k);
    if (hi > windows)
        hi = windows;
    // From the last window to the first, so that the collector, which takes
    // the top entry first, marks them in the order of the table, and then
    // the pieces, the nearest first
    for (size_t w = hi; w-- > lo;) {
        size_t i = w * e->per;
        // The entries of the window, fewer in the last one
        size_t m = n - i < e->per ? n - i : e->per;
        GC_word bm = m == e->per ? e->bm : e->bm & ~(~(GC_word)0 >> (e->stride * m));
        top = GC_ms_push_obj_descr((GC_word *)entries + i * e->stride, bm | GC_DS_BITMAP, top, lim);
    }
    return top;
}

// The collector reads the dirty bits only in incremental mode (generational
// mode). There, memory that code without the write barrier writes pointers
// into comes from a collector kind that every read rescans
// (GC_set_kind_always_rescanned): libuv writes into the uv loops, handles and
// requests, inside API calls and inside uv_run. libuv's own allocations are
// uncollectable, which the collector also rescans at every read. Every
// allocation from the kind takes the allocator lock, once per uv request such
// as a TCP shutdown, as GC_generic_malloc allocates from the global free lists
// of the kind. In ordinary mode the functions below return ordinary GC memory
// instead, which uv requests get from the thread's own free lists. GC_INIT
// sets the mode, before the first of these allocations, and nothing changes
// it afterwards.
static int acton_rescanned_kind = -1;

static void acton_init_rescanned_kind(void) {
    acton_rescanned_kind = (int)GC_new_kind(GC_new_free_list(), 0 | GC_DS_LENGTH, 1, 1);
    GC_set_kind_always_rescanned(acton_rescanned_kind, 1);
}

static void *gc_malloc_rescanned(size_t size) {
    return GC_generic_malloc(size, acton_rescanned_kind);
}

void *acton_malloc_rescanned(size_t size) {
    // C library memory while the allocator is the C library's, ordinary GC
    // memory in ordinary mode
    if (acton_alloc_libc || !GC_is_incremental_mode())
        return acton_malloc(size);
    return gc_malloc_rescanned(size);
}

// In incremental mode the object starts up to align - 1 bytes before the
// returned pointer, which keeps it alive: the collector recognizes interior
// pointers.
void *acton_gc_malloc_rescanned_aligned(size_t align, size_t size) {
    if (!GC_is_incremental_mode())
        return GC_memalign(align, size);
    char *p = gc_malloc_rescanned(size + align - 1);
    if (p == NULL)
        return NULL;
    return (void *)(((uintptr_t)p + align - 1) & ~((uintptr_t)align - 1));
}

// libuv also allocates with realloc(NULL, n), for example the watchers array
// of a loop, which holds pointers into the uv handles. GC_realloc(NULL, n)
// returns ordinary GC memory, so in incremental mode such memory comes from
// the rescanned kind. GC_realloc keeps the kind of an existing object.
static void *uv_gc_realloc(void *ptr, size_t size) {
    if (ptr == NULL && GC_is_incremental_mode())
        return gc_malloc_rescanned(size);
    return GC_realloc(ptr, size);
}

void acton_init_alloc() {
    // Allocator regimes for the native IO stack:
    //
    // tlsuv and mbedtls live on the libc heap with real malloc/free. tlsuv
    // objects (the per-connection TLS engine especially) are reachable only
    // through libc-allocated structs owned by net.ext.c, and Boehm GC does
    // not scan libc memory: a GC-allocated engine looks unreachable and is
    // collected mid-connection, leaving a dangling pointer behind. Real
    // malloc/free ties their lifetimes to explicit close calls (with GC
    // finalizers via __cleanup__ as a safety net) instead of GC reachability.
    //
    // libuv's internal allocations use GC_malloc_uncollectable + GC_free:
    // they must be GC-SCANNED because they are load-bearing GC roots - the
    // loop's watchers array holds the only reference to idle GC-allocated uv
    // handles (and through handle->data, their actors) once an application
    // retains a connection only via its callbacks. They must also never be
    // collected, because tlsuv now stores libuv allocations (e.g. the
    // getaddrinfo request buffer) inside its own libc structs where the
    // collector cannot see them. libuv pairs every internal allocation with
    // a free, so GC_free reclaims them deterministically.
    //
    // uv handles and requests allocated by Acton code are GC memory from
    // acton_malloc_rescanned, except write, connect and UDP send requests,
    // which are C library memory from io_request_alloc; libuv never frees
    // those (caller-owned).
    //
    // mbedtls needs no setup: with MBEDTLS_PLATFORM_MEMORY its allocator
    // hooks default to calloc/free, which is the regime we want, and nothing
    // may re-point them mid-run - mbedtls allocates and frees on widely
    // separated code paths, so an allocator change frees objects through the
    // wrong regime. (acton_replace_allocator used to re-point them on every
    // call.) tlsuv_set_allocator passes its calloc/free pair through to
    // mbedtls and also re-points libuv (tlsuv src/alloc.c), so it runs first
    // and uv_replace_allocator then overrides libuv.
    tlsuv_set_allocator(malloc,
                        realloc,
                        calloc,
                        free);

    acton_init_class_kind();
    acton_init_count_kinds();
    acton_init_rescanned_kind();
    uv_replace_allocator(uv_gc_malloc,
                         uv_gc_realloc,
                         uv_gc_calloc,
                         GC_free);
}

int acton_replace_allocator(acton_malloc_func malloc_func,
                            acton_malloc_func malloc_atomic_func,
                            acton_realloc_func realloc_func,
                            acton_calloc_func calloc_func,
                            acton_free_func free_func,
                            acton_strdup_func strdup_func,
                            acton_strndup_func strndup_func) {
    if (malloc_func == NULL || malloc_atomic_func == NULL ||
        realloc_func == NULL || calloc_func == NULL ||
        free_func == NULL || strdup_func == NULL ||
        strndup_func == NULL
        ) {
        return -1;
    }

    acton__allocator.malloc = malloc_func;
    acton__allocator.malloc_atomic = malloc_atomic_func;
    acton__allocator.realloc = realloc_func;
    acton__allocator.calloc = calloc_func;
    acton__allocator.free = free_func;
    acton__allocator.strdup = strdup_func;
    acton__allocator.strndup = strndup_func;
    acton_alloc_libc = calloc_func != GC_calloc;
    acton__allocator.malloc_cleared = acton_alloc_libc ? acton_calloc1 : GC_malloc;

    // bsdnt only allocates limb arrays and digit strings, never pointers
    bsdnt_replace_allocator(acton__allocator.malloc_atomic,
                            acton_realloc_atomic,
                            acton__allocator.free);

    return 0;
}

void* acton_malloc(size_t size) {
    return acton__allocator.malloc_cleared(size);
}

void* acton_malloc_atomic(size_t size) {
    return acton__allocator.malloc_atomic(size);
}

void* acton_realloc(void* ptr, size_t size) {
    return acton__allocator.realloc(ptr, size);
}

// GC_realloc gives the new copy the kind of the old object, so growing a
// pointer-free buffer keeps it pointer-free. Only realloc(NULL, n) has no
// object to take the kind from and would return scanned memory, so a new
// buffer comes from malloc_atomic instead.
void* acton_realloc_atomic(void* ptr, size_t size) {
    if (ptr == NULL)
        return acton__allocator.malloc_atomic(size);
    return acton__allocator.realloc(ptr, size);
}


void* acton_calloc(size_t count, size_t size) {
    return acton__allocator.calloc(count, size);
}

void acton_free(void* ptr) {
    int saved_errno;

    /* The system allocator the assumption that errno is not modified but custom
     * allocators may not be so careful.
     */
    saved_errno = errno;
    acton__allocator.free(ptr);
    errno = saved_errno;
}

char *acton_strdup(const char *s) {
    return acton__allocator.strdup(s);
}

char *acton_strndup(const char *s, size_t n) {
    return acton__allocator.strndup(s, n);
}


void* acton_gc_malloc(size_t size) {
    return GC_malloc(size);
}

void* acton_gc_malloc_atomic(size_t size) {
    return GC_malloc_atomic(size);
}

void* acton_gc_realloc(void* ptr, size_t size) {
    return GC_realloc(ptr, size);
}

void* acton_gc_calloc(size_t count, size_t size) {
    return GC_calloc(count, size);
}

void acton_gc_free(void* ptr) {
    return GC_free(ptr);
}

char *acton_gc_strdup(const char *s) {
    return GC_strdup(s);
}

char *acton_gc_strndup(const char *s, size_t n) {
    return GC_strndup(s, n);
}
