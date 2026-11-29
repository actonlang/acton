#include <unistd.h>

// The event loop of the current worker thread, from the RTS (rts/io.h)
uv_loop_t *get_uv_loop();

void ddb_test_cptrQ___ext_init__() {}

void *ddb_test_cptrQ_gc_object() {
    return acton_malloc(64);
}

// A cptr result is never NULL
void *ddb_test_cptrQ_c_memory() {
    void *p = malloc(64);
    if (p == NULL)
        RAISE(B_MemoryError, actStrFromCString("malloc gave no memory"));
    return p;
}

int64_t ddb_test_cptrQ_process_id() {
    return (int64_t)getpid();
}

B_NoneType ddb_test_cptrQ_block_in(int64_t pid) {
    while ((int64_t)getpid() == pid)
        sleep(1);
    return B_None;
}

// __resume__ runs only after a restore, which gives p back NULL, so Plain
// gives up and reports that through the callback of its owner. A p that is
// not NULL gives another report, which Keeper prints as RESTORED FAIL.
B_NoneType ddb_test_cptrQ_PlainD___resume__(ddb_test_cptrQ_Plain self) {
    $action f = self->report;
    f->$class->__asyn__(f, actStrFromCString(self->p == NULL ? "gave up" : "p is not NULL"));
    return B_None;
}

// The loop keeps the address of the timer, which is never closed, so this
// memory is never freed. The collector scans it, so it keeps the actor alive.
struct loop_send {
    uv_timer_t timer;
    ddb_test_cptrQ_Looper actor;
};

// On the event loop no actor runs, so the message goes to the local queue
// of Looper, not to its database queue
static void loop_send_cb(uv_timer_t *t) {
    struct loop_send *s = t->data;
    s->actor->$class->take_plain(s->actor, acton_malloc(64));
    uv_timer_stop(t);
}

$R ddb_test_cptrQ_LooperD__send_from_loopG_local(ddb_test_cptrQ_Looper self, $Cont c$cont) {
    struct loop_send *s = GC_malloc_uncollectable(sizeof(*s));
    s->actor = self;
    uv_timer_init(get_uv_loop(), &s->timer);
    s->timer.data = s;
    uv_timer_start(&s->timer, loop_send_cb, 50, 0);
    return $R_CONT(c$cont, B_None);
}
