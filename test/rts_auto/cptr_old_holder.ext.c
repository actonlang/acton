#include <string.h>

#define TRACK_SLOTS 1024
#define TRACK_MAGIC 0x5a5a00c0ffee0001ULL

// The collector clears track_links[i] when the object registered for it
// becomes unreachable. The link holds the address disguised, so that this
// root does not keep the object alive.
static GC_hidden_pointer track_links[TRACK_SLOTS];

struct tracked {
    uint64_t magic;
    void *fill[511];
};

void cptr_old_holderQ___ext_init__() {}

static void track_link(int64_t slot, void *obj) {
    if (slot < 0 || slot >= TRACK_SLOTS)
        $RAISE((B_BaseException)$NEW(B_ValueError, $FORMAT("slot %lld out of range", (long long)slot)));
    GC_unregister_disappearing_link((void **)&track_links[slot]);
    track_links[slot] = GC_HIDE_POINTER(obj);
    GC_general_register_disappearing_link((void **)&track_links[slot], obj);
}

void *cptr_old_holderQ_tracked_new(int64_t slot) {
    struct tracked *t = acton_malloc(sizeof(*t));
    t->magic = TRACK_MAGIC;
    track_link(slot, t);
    return t;
}

B_NoneType cptr_old_holderQ_track(int64_t slot, cptr_old_holderQ_Target t) {
    track_link(slot, t);
    return B_None;
}

bool cptr_old_holderQ_tracked_alive(int64_t slot) {
    return track_links[slot] != 0;
}

// Overwrites the stack below the caller, so that stale copies of addresses
// in dead frames do not keep objects alive in the collection that follows.
static void __attribute__((noinline)) track_clear_stack(void) {
    volatile char buf[65536];
    memset((char *)buf, 0, sizeof(buf));
}

B_NoneType cptr_old_holderQ_collect() {
    track_clear_stack();
    GC_gcollect();
    return B_None;
}

B_NoneType cptr_old_holderQ_garbage(int64_t n) {
    for (int64_t i = 0; i < n; i++) {
        void *volatile g = acton_malloc(64);
        (void)g;
    }
    return B_None;
}

uint64_t cptr_old_holderQ_gc_count() {
    return (uint64_t)GC_get_gc_no();
}
