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

// The allocator that acton_malloc and the others call. builtin/int.zig calls
// malloc_atomic through it for the boxes it makes: LTO inlines
// acton_malloc_atomic into C callers but cannot see Zig code.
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
// fields the caller loaded s->str and res->str from, so a loop like
// res->str[i] = s->str[t] has to load s->str and res->str again after every
// byte. With it, the caller keeps loaded pointers and values in registers
// across the stores, and the compiler can vectorize a loop that copies into the
// new object. GC_ATTR_ALLOC_SIZE and GC_ATTR_CALLOC_SIZE give the size of the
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

// An object of a class: size bytes whose first word, $class, points to the
// class struct methods. $class is stored before the caller writes any field.
// kind is a constant at every call: GC_I_NORMAL gives memory that the
// collector scans, from acton_malloc, cleared, and GC_I_PTRFREE memory that
// it does not scan, from acton_malloc_atomic, not cleared, so the caller
// writes every field. Always inlined: an out-of-line copy would store $class
// after a call that is not a tail call, which costs a frame on every
// allocation.
//
// Zig code cannot call it, so unfilled and tuple3 in builtin/str.zig,
// new_bytes in acton.zig and tuple2 in builtin/int.zig allocate as it does
// for GC_I_NORMAL, and box and complex in builtin/int.zig as it does for
// GC_I_PTRFREE: keep them in step.
__attribute__((__always_inline__))
static inline void *acton_new(size_t size, const void *methods, int kind) {
    void *p = kind == GC_I_PTRFREE ? acton_malloc_atomic(size) : acton_malloc(size);
    *(const void **)p = methods;
    return p;
}

// Like acton_new, but straight from the collector, not through the
// allocator table, which holds the C library's functions while modules
// initialize. Only $NEWACTOR, B_MsgG_new and $CONSTCONT use it. The top
// level of a module has effect mut at most, so it calls neither the
// constructors of actors, which have effect com and call $NEWACTOR, nor
// code of effect proc or action. B_MsgG_new makes the messages of $ASYNC,
// $AFTER, $AFTER_NOW and $COMPLETED. The RTS and the generated code call
// these four and $CONSTCONT only from code of effect proc or action, such
// as B_ActorD___startup__, the action __startup__ of Actor, and the action
// closures that the event loops call. A C extension that calls them from
// a def, also through the __asyn__ of an action, relies on that def not
// running while modules initialize. BOOTSTRAP calls $NEWACTOR, also through
// $ROOT, and main() calls BOOTSTRAP and starts the event loops only after
// module initialization. The deserializers of B_Msg and B_Actor allocate
// with acton_new instead: the builtin deserialize(), which the top level of
// a module can call, runs them. kind is a constant at every call.
__attribute__((__always_inline__))
static inline void *acton_new_gc(size_t size, const void *methods, int kind) {
    void *p = kind == GC_I_PTRFREE ? GC_malloc_atomic(size) : GC_malloc(size);
    *(const void **)p = methods;
    return p;
}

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
