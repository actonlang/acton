/*
 * Copyright (C) 2019-2021 Data Ductus AB
 *
 * Redistribution and use in source and binary forms, with or without modification, are permitted provided that the following conditions are met:
 *
 * 1. Redistributions of source code must retain the above copyright notice, this list of conditions and the following disclaimer.
 *
 * 2. Redistributions in binary form must reproduce the above copyright notice, this list of conditions and the following disclaimer in the documentation and/or other materials provided with the distribution.
 *
 * 3. Neither the name of the copyright holder nor the names of its contributors may be used to endorse or promote products derived from this software without specific prior written permission.
 *
 * THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDERS AND CONTRIBUTORS "AS IS" AND ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT LIMITED TO, THE IMPLIED WARRANTIES OF MERCHANTABILITY AND FITNESS FOR A PARTICULAR PURPOSE ARE DISCLAIMED. IN NO EVENT SHALL THE COPYRIGHT HOLDER OR CONTRIBUTORS BE LIABLE FOR ANY DIRECT, INDIRECT, INCIDENTAL, SPECIAL, EXEMPLARY, OR CONSEQUENTIAL DAMAGES (INCLUDING, BUT NOT LIMITED TO, PROCUREMENT OF SUBSTITUTE GOODS OR SERVICES; LOSS OF USE, DATA, OR PROFITS; OR BUSINESS INTERRUPTION) HOWEVER CAUSED AND ON ANY THEORY OF LIABILITY, WHETHER IN CONTRACT, STRICT LIABILITY, OR TORT (INCLUDING NEGLIGENCE OR OTHERWISE) ARISING IN ANY WAY OUT OF THE USE OF THIS SOFTWARE, EVEN IF ADVISED OF THE POSSIBILITY OF SUCH DAMAGE.
 */

#ifdef __linux__
#ifndef _GNU_SOURCE
#define _GNU_SOURCE 1
#endif
#endif

#ifdef ACTON_THREADS
#define GC_THREADS 1
#endif
#include <gc.h>
#include <acton_gc_config.h>

#if defined(_WIN32) || defined(_WIN64)
#else
#include <termios.h>
#endif
#include <unistd.h>
#if defined(ACTON_THREADS) || defined(__APPLE__) || defined(__linux__)
#include <pthread.h>
#endif
#include <stdio.h>
#include <stdarg.h>
#ifdef ACTON_DB
#include <uuid/uuid.h>
#endif
#include <signal.h>

#include <time.h>
#include <stdlib.h>

// Windows
#ifdef _WIN32
#else
#include <sys/un.h>
#include <sys/time.h>
#include <sys/wait.h>
#include <sys/resource.h>
#include <sys/stat.h>
#include <errno.h>
#include <fcntl.h>
#include <spawn.h>
#endif
#ifdef __APPLE__
#include <mach/mach_time.h>
#include <sys/sysctl.h>
#endif
#ifdef __x86_64__
#include <cpuid.h>
#endif
#ifdef __linux__
#include <sys/prctl.h>
#ifdef ACTON_GC_DISABLE_THP
#include <sys/mman.h>
#endif
#endif

#include "common.h"
#include "common.c"

#include "yyjson.h"
#include "rts.h"

#include <uv.h>

// The worker clock, defined below. Callers of ENQ_ready above the definition
// read their ready stamps with it.
static inline int64_t now_ns(void);

// Ready stamps are microseconds of the worker clock in 32 bits, so they fit
// in the padding of a message ($ready_us in struct B_Msg). They wrap every
// 71.6 minutes, so compare them only by their difference, a signed 32-bit
// number: a stamp from 35.8 to 71.6 minutes after another comes out before
// it. Stamps taken on different threads get compared, for example when a
// worker takes an actor that another thread made ready. On a machine with
// several x86 sockets whose TSCs are not in step, a difference between
// stamps taken on two sockets is off by the offset between their TSCs, and
// can come out negative. The worker clock never reads below 0, so stamp_us
// divides ns as an unsigned number, which saves an instruction on x86_64.
static inline uint32_t stamp_us(int64_t ns) {
    return (uint32_t)((uint64_t)ns / 1000);
}
static inline int32_t stamp_diff(uint32_t a, uint32_t b) {
    return (int32_t)(a - b);
}

#include "q.c"

#include "io.c"

#include "log.c"
#include "perf.c"
#include "netstring.h"
#include "../builtin/env.h"
#include "../builtin/function.h"

#ifdef ACTON_DB
#include "../backend/client_api.h"
#include "../backend/fastrand.h"
extern struct dbc_stat dbc_stats;
#endif

#ifndef _WIN32
struct sigaction sa_abrt, sa_hup, sa_ill, sa_int, sa_pipe, sa_quit, sa_segv, sa_term;
#endif

char rts_verbose = 0;
char rts_debug = 0;
int64_t num_wthreads = -1;

char rts_exit = 0;
int return_val = 0;

char *appname = NULL;
pid_t pid;

uv_loop_t *aux_uv_loop = NULL;
uv_loop_t *uv_loops[MAX_WTHREADS];
uv_async_t stop_ev[MAX_WTHREADS];
uv_async_t wake_ev[MAX_WTHREADS];
uv_check_t work_ev[MAX_WTHREADS];
uv_prepare_t poll_ev[MAX_WTHREADS];
WorkerCtx wctxs[MAX_WTHREADS];

char *mon_log_path = NULL;
int mon_log_period = 30;
char *mon_socket_path = NULL;


struct wt_stat wt_stats[MAX_WTHREADS];

// Conveys current thread status, like what is it doing?
enum WT_State {WT_NoExist = 0, WT_Working = 1, WT_Idle = 2, WT_Sleeping = 3};
const char *WT_State_name[4] = {"poof", "work", "idle", "sleep"};

/*
 * Custom printf macros for printing verbose and debug information
 * RTS Debug Printf   = rtsd_printf
 */
#ifdef DEV
#define rtsd_printf(...) if (rts_debug) log_debug(__VA_ARGS__)
#else
#define rtsd_printf(...)
#endif


#if defined(IS_MACOS)
#include <sys/types.h>
#include <mach/mach_init.h>
#include <mach/thread_policy.h>

typedef struct cpu_set {
  uint32_t    count;
} cpu_set_t;

static inline void
CPU_ZERO(cpu_set_t *cs) { cs->count = 0; }

static inline void
CPU_SET(int num, cpu_set_t *cs) { cs->count |= (1 << num); }

static inline int
CPU_ISSET(int num, cpu_set_t *cs) { return (cs->count & (1 << num)); }

kern_return_t thread_policy_set(
                    thread_t thread,
                    thread_policy_flavor_t flavor,
                    thread_policy_t policy_info,
                    mach_msg_type_number_t count);

int pthread_setaffinity_np(pthread_t thread, size_t cpu_size, cpu_set_t *cpu_set) {
    int core = 0;
    for (core = 0; core < 8 * cpu_size; core++) {
        if (CPU_ISSET(core, cpu_set))
            break;
    }
    thread_affinity_policy_data_t policy = { core };

    thread_port_t mach_thread = pthread_mach_thread_np(thread);
    thread_policy_set(mach_thread, THREAD_AFFINITY_POLICY, (thread_policy_t)&policy, 1);

    return 0;
}
#endif

extern void $ROOTINIT();
extern B_Actor $ROOT();

struct mpmcq rqs[NUM_RQS];
struct mpmcq lrqs[MAX_WTHREADS];

B_Actor root_actor = NULL;
B_Env env_actor = NULL;

struct TimedMsg {
    B_Msg msg;
    uint64_t sequence;
};

// Stable min-heap.
static struct TimedMsg *timerQ = NULL;
static size_t timerQ_len = 0;
static size_t timerQ_capacity = 0;
static uint64_t timerQ_sequence = 0;
static $Lock timerQ_lock;

// Every actor and message has a key, a negative number that is unique within
// the process. BOOTSTRAP() gives env and root the keys ENV_KEY and ROOT_KEY,
// so that deserialize_system() finds them after a restart. All other keys come
// from get_next_key() and start at key_top: FIRST_KEY, or below the smallest
// key that deserialize_system() restored.
#define ENV_KEY (-11)
#define ROOT_KEY (-12)
#define FIRST_KEY (-1024)
static int64_t key_top;
// The next key for threads that are not workers (see get_next_key())
static _Atomic int64_t other_key;

int64_t timer_consume_hd = 0;       // Lacks protection, although spinlocks wouldn't help concurrent increments. Must fix in db!

// The runtime's clock, in microseconds. Message baselines, and the timer
// queue that orders messages by them, are times on this clock, and thread 0's
// timer for the timed message queue counts on the same clock. It is
// CLOCK_BOOTTIME on Linux, or CLOCK_MONOTONIC on kernels whose timerfd
// rejects CLOCK_BOOTTIME, mach_continuous_time() on macOS, and uv_hrtime(),
// the clock that libuv's timers count on, elsewhere. The operating system
// keeps these clocks. They never go back, setting the wall clock does not
// move them, and they keep their count across a sleep, also on machines where
// a sleep resets the CPU's own counter. Serialized messages carry their
// baseline as wall clock time (B_MsgD___serialize__).
#if defined(__linux__)
// Set by init_clock()
static clockid_t rts_clock = CLOCK_BOOTTIME;
#elif defined(__APPLE__)
// Converts mach time to nanoseconds. Set by init_clock().
static mach_timebase_info_data_t rts_timebase;
#endif

time_t current_time() {
#if defined(__linux__)
    struct timespec ts;
    clock_gettime(rts_clock, &ts);
    return (int64_t)ts.tv_sec * 1000000 + ts.tv_nsec / 1000;
#elif defined(__APPLE__)
    return mach_continuous_time() * rts_timebase.numer / rts_timebase.denom / 1000;
#else
    return uv_hrtime() / 1000;
#endif
}

// The wall clock's time minus current_time(), in microseconds
static time_t wall_offset_us(void) {
    uv_timespec64_t ts;
    if (uv_clock_gettime(UV_CLOCK_REALTIME, &ts) != 0) {
        log_error("uv_clock_gettime() failed");
        return 0;
    }
    return ts.tv_sec * 1000000 + ts.tv_nsec / 1000 - current_time();
}

#ifdef ACTON_THREADS
_Thread_local WorkerCtx thread_wctx;

pthread_mutex_t rts_exit_lock = PTHREAD_MUTEX_INITIALIZER;
pthread_cond_t rts_exit_signal = PTHREAD_COND_INITIALIZER;

#define NUM_THREADS num_wthreads+1

WorkerCtx get_wctx() {
    WorkerCtx wctx = GET_WCTX();
    assert(wctx != NULL);
    return wctx;
}

int get_wtid() {
    return (int)get_wctx()->id;
}

void pin_actor_affinity() {
    B_Actor a = GET_SELF();
    int64_t i = get_wctx()->id;
    log_debug("Pinning affinity for %s actor %" PRId64 " to current WT %" PRId64, a->$class->$name, a->$globkey, i);
    a->$affinity = i;
}

void set_actor_affinity(int wthread_id) {
    B_Actor a = GET_SELF();
    log_debug("Setting affinity for %s actor %" PRId64 " to WT %d", a->$class->$name, a->$globkey, wthread_id);
    a->$affinity = wthread_id;
}
#else // ACTON_THREADS
B_Actor self_actor;

#define NUM_THREADS 1

WorkerCtx get_wctx() { return GET_WCTX(); }
int get_wtid() { return (int)get_wctx()->id; }
void pin_actor_affinity() { }
void set_actor_affinity(int wthread_id) { }
#endif // ACTON_THREADS

#ifdef ACTON_THREADS
static pthread_mutex_t sync_pause_lock = PTHREAD_MUTEX_INITIALIZER;
static pthread_cond_t sync_pause_cond = PTHREAD_COND_INITIALIZER;
// Every worker reads the request flag before each continuation, and it is
// written only when a pause starts or ends. It has a cache line of its own
// so that the check stays a load from the reader's own cache. The flag is
// written with atomic_exchange(): if it were only loaded and stored, the
// compiler could replace the struct with its field and drop the padding.
static struct {
    _Atomic int requested;
} __attribute__((aligned(128))) sync_pause_flag;
static int sync_pause_owner = -1;
static int sync_pause_parked_count = 0;
static int sync_pause_workers_are_started = 0;
static int sync_pause_parked[MAX_WTHREADS];

static void sync_pause_clear_parked(void) {
    for (int i = 0; i <= num_wthreads; i++) {
        sync_pause_parked[i] = 0;
    }
}

static void wake_all_wt(void) {
    // Workers read the pause request without a lock (maybe_sync_pause), so
    // order it before uv_async_send()'s read of a pending wake, as in
    // wake_loop()
    atomic_thread_fence(memory_order_seq_cst);
    for (int i = 0; i <= num_wthreads; i++) {
        uv_async_send(&wake_ev[i]);
    }
}

static void sync_pause_wait(void) {
    struct timespec ts;
    clock_gettime(CLOCK_REALTIME, &ts);
    // Use a bounded wait so pause owners and parked workers re-check rts_exit
    // even if shutdown starts without a matching condition broadcast.
    ts.tv_nsec += 10 * 1000 * 1000;
    if (ts.tv_nsec >= 1000 * 1000 * 1000) {
        ts.tv_sec++;
        ts.tv_nsec -= 1000 * 1000 * 1000;
    }
    pthread_cond_timedwait(&sync_pause_cond, &sync_pause_lock, &ts);
}

int acton_sync_pause_begin(void) {
    WorkerCtx wctx = GET_WCTX();
    if (wctx == NULL || wctx->id < 0 || wctx->id > num_wthreads) {
        return -1;
    }
    int owner = (int)wctx->id;

    pthread_mutex_lock(&sync_pause_lock);
    if (!sync_pause_workers_are_started || sync_pause_flag.requested) {
        pthread_mutex_unlock(&sync_pause_lock);
        return -1;
    }
    if (rts_exit) {
        pthread_mutex_unlock(&sync_pause_lock);
        return -1;
    }

    atomic_exchange(&sync_pause_flag.requested, 1);
    sync_pause_owner = owner;
    sync_pause_parked_count = 0;
    sync_pause_clear_parked();

    wake_all_wt();
    while (sync_pause_parked_count < num_wthreads && !rts_exit) {
        sync_pause_wait();
    }
    if (rts_exit) {
        atomic_exchange(&sync_pause_flag.requested, 0);
        sync_pause_owner = -1;
        sync_pause_parked_count = 0;
        pthread_cond_broadcast(&sync_pause_cond);
        pthread_mutex_unlock(&sync_pause_lock);
        return -1;
    }

    pthread_mutex_unlock(&sync_pause_lock);
    return 0;
}

void acton_sync_pause_end(void) {
    WorkerCtx wctx = GET_WCTX();
    if (wctx == NULL || wctx->id < 0 || wctx->id > num_wthreads) {
        return;
    }
    int owner = (int)wctx->id;

    pthread_mutex_lock(&sync_pause_lock);
    if (!sync_pause_flag.requested || sync_pause_owner != owner) {
        pthread_mutex_unlock(&sync_pause_lock);
        return;
    }

    atomic_exchange(&sync_pause_flag.requested, 0);
    sync_pause_owner = -1;
    sync_pause_parked_count = 0;
    pthread_cond_broadcast(&sync_pause_cond);
    pthread_mutex_unlock(&sync_pause_lock);
}

// Called from the worker loop between actor continuations. If a sync pause is
// active, non-owner workers park here while the owner runs the synchronized op.
static void maybe_sync_pause(void) {
    // Without a pause request this is one load. A worker that reads the
    // flag just before a pause starts sees it at its next check; the pause
    // owner waits until every worker has parked.
    if (!atomic_load_explicit(&sync_pause_flag.requested, memory_order_relaxed))
        return;
    WorkerCtx wctx = GET_WCTX();
    if (wctx == NULL || wctx->id < 0 || wctx->id >= MAX_WTHREADS) {
        return;
    }
    int id = (int)wctx->id;

    pthread_mutex_lock(&sync_pause_lock);
    while (sync_pause_flag.requested && id != sync_pause_owner && !rts_exit) {
        if (!sync_pause_parked[id]) {
            sync_pause_parked[id] = 1;
            sync_pause_parked_count++;
            pthread_cond_broadcast(&sync_pause_cond);
        }
        sync_pause_wait();
    }
    pthread_mutex_unlock(&sync_pause_lock);
}

static void sync_pause_workers_started(void) {
    pthread_mutex_lock(&sync_pause_lock);
    sync_pause_workers_are_started = 1;
    pthread_mutex_unlock(&sync_pause_lock);
}
#else
int acton_sync_pause_begin(void) { return 0; }
void acton_sync_pause_end(void) { }
static void maybe_sync_pause(void) { }
static void sync_pause_workers_started(void) { }
#endif

// Wake the loop that ev belongs to, after the caller made something visible
// that its thread reads without a lock: an actor in its pinned queue, whose
// head it reads before taking the lock. uv_async_send() sends nothing while
// an earlier wake is still pending, and it learns that from a plain read.
// Without a full fence, that read can complete before the caller's stores
// are visible to the loop's thread. The loop may then take the earlier wake,
// clear it, look and find nothing, while we see the wake as pending and send
// nothing. The fence keeps the read after the caller's stores: either we
// send a wake, or the loop has yet to take the pending one and sees the
// stores when it does.
static inline void wake_loop(uv_async_t *ev) {
    atomic_thread_fence(memory_order_seq_cst);
    uv_async_send(ev);
}

#ifdef ACTON_THREADS
static void wake_searcher(void);
#endif

// For SHARED_RQ, wake a parked worker to take from the injection queue or
// steal, unless a thread already holds the searching role (wake_searcher).
// For any other wtid, wake that worker's loop to take from its queues.
void wake_wt(int wtid) {
#ifdef ACTON_THREADS
    // wake up corresponding worker threads....
    if (wtid == SHARED_RQ) {
        wake_searcher();
    } else {
        // thread specific queue
        wake_loop(&wake_ev[wtid]);
    }
#else
    uv_async_send(&wake_ev[wtid]);
#endif

}

void reset_timeout() {
    // Wake up timerQ thread
    uv_async_send(&wake_ev[0]);
}
// Keys only need to be unique. Worker w hands out key_top - w and then every
// key_step-th number below it, where key_step is the number of workers plus
// one. The worker keeps its next key in its context, so taking a key writes
// no shared memory. The sequence that is left over is for threads that are
// not workers. They take their keys from other_key with an atomic
// subtraction. A finalizer can send a message, and it runs on whichever thread
// allocates memory. For example, with workers 0 to 3 (num_wthreads 3),
// key_step is 5. From key_top -1024, worker 0 hands out -1024, -1029, -1034
// and so on, worker 3 hands out -1027, -1032, -1037, and threads that are not
// workers take -1028, -1033, -1038.
int64_t get_next_key() {
    WorkerCtx wctx = GET_WCTX();
    if (!wctx)
        return atomic_fetch_sub_explicit(&other_key, num_wthreads + 2, memory_order_relaxed);
    int64_t key = wctx->key_next;
    wctx->key_next = key - wctx->key_step;
    return key;
}

static void start_worker_keys(WorkerCtx wctx) {
    wctx->key_next = key_top - wctx->id;
    wctx->key_step = num_wthreads + 2;
}

// Makes all keys from now on start at top. Only the main thread runs at this
// point; the other workers start their keys in main_loop().
static void start_keys(int64_t top) {
    key_top = top;
    atomic_store_explicit(&other_key, top - num_wthreads - 1, memory_order_relaxed);
    start_worker_keys(get_wctx());
}

#define ACTORS_TABLE    ($WORD)0
#define MSGS_TABLE      ($WORD)1
#define MSG_QUEUE       ($WORD)2

#define TIMER_QUEUE     0           // Special key in table MSG_QUEUE

#ifdef ACTON_DB
remote_db_t * db = NULL;
#endif


#if defined(_WIN32) || defined(_WIN64)
// TODO: termios support in windows?
#else
struct termios old_stdin_attr;
// set_stdin() sets this before it changes the terminal settings of stdin.
// Only then are the settings in old_stdin_attr restored at exit.
bool stdin_attr_changed = false;

// Restore the terminal settings of stdin from startup, if set_stdin() changed
// them, unless the process is in a background process group of its controlling
// terminal. From there tcsetattr() stops the process with SIGTTOU, or, in a
// signal handler that blocks SIGTTOU, changes the settings under the
// foreground job. tcgetpgrp() fails when stdin is not the controlling
// terminal. Async-signal-safe, so the signal handlers call it.
static void restore_stdin_attr(void) {
    pid_t fg = tcgetpgrp(STDIN_FILENO);
    if (stdin_attr_changed && (fg == -1 || fg == getpgrp()))
        tcsetattr(STDIN_FILENO, TCSANOW, &old_stdin_attr);
}
#endif

////////////////////////////////////////////////////////////////////////////////////////

// Only the RTS makes a Msg. The class in __builtin__.act has no __init__, so
// Acton code cannot make one.
B_Msg B_MsgG_new(B_Actor to, $Cont cont, time_t baseline, $WORD value) {
    B_Msg m = acton_new_gc(sizeof(struct B_Msg), &B_MsgG_methods, ACTON_GC_CLASS_KIND);
    m->$next = NULL;
    m->$to = to;
    m->$cont = cont;
    m->$waiting = NULL;
    m->$baseline = baseline;
    m->value = value;
    // No other thread can see the new message yet, so the store needs no
    // ordering
    atomic_store_explicit(&m->$wait_lock, 0, memory_order_relaxed);
    m->$globkey = get_next_key();
    return m;
}


////////////////////////////////////////////////////////////////////////

bool B_MsgD___bool__(B_Msg self) {
  return true;
}

B_str B_MsgD___str__(B_Msg self) {
  return $FORMAT("<B_Msg object at %p>", self);
}

B_str B_MsgD___repr__(B_Msg self) {
  return B_MsgD___str__(self);
}

void B_MsgD___serialize__(B_Msg self, $Serial$state state) {
    $step_serialize(self->$to,state);
    $step_serialize(self->$cont,state);
    time_t wall = self->$baseline + wall_offset_us();
    $val_serialize(ITEM_ID,&wall,state);
    $step_serialize(self->value,state);
}


B_Msg B_MsgD___deserialize__(B_Msg res, $Serial$state state) {
    if (!res) {
        res = acton_new(sizeof(struct B_Msg), &B_MsgG_methods, ACTON_GC_CLASS_KIND);
        if (!state)
            return res;
        B_dictD_setitem(state->done, toB_int(state->row_no-1), res);
    }
    res->$next = NULL;
    ACTON_STORE(res, res->$to, $step_deserialize(state));
    ACTON_STORE(res, res->$cont, $step_deserialize(state));
    res->$waiting = NULL;
    res->$baseline = (time_t)$val_deserialize(state) - wall_offset_us();
    ACTON_STORE(res, res->value, $step_deserialize(state));
    atomic_store_explicit(&res->$wait_lock, 0, memory_order_relaxed);
    return res;
}

////////////////////////////////////////////////////////////////////////////////////////

// Allocation-time state is independent of the language initializer chain.
void $ActorHeaderInit(B_Actor a) {
    a->$next = NULL;
    a->B_Msg = NULL;
    a->$outgoing = NULL;
    a->$newborns = NULL;
    a->$waitsfor = NULL;
    a->$consume_hd = 0;
    a->$catcher = NULL;
    // No other thread can see the new actor yet
    atomic_store_explicit(&a->B_Msg_lock, 0, memory_order_relaxed);
    a->$globkey = get_next_key();
    a->$affinity = SHARED_RQ;
    rtsd_printf("# New Actor %" PRId64 " at %p of class %s", a->$globkey, a, a->$class->$name);
}

B_NoneType B_ActorD___init__(B_Actor self) {
    return B_None;
}

B_NoneType B_ActorD___resume__(B_Actor self) {
  return B_None;
}

B_NoneType B_ActorD___cleanup__(B_Actor self) {
  return B_None;
}

void B_ActorD___serialize__(B_Actor self, $Serial$state state) {
    $step_serialize(self->$waitsfor,state);
    $val_serialize(ITEM_ID,&self->$consume_hd,state);
    $step_serialize(self->$catcher,state);
}

B_Actor B_ActorD___deserialize__(B_Actor res, $Serial$state state) {
    if (!res) {
        res = acton_new(sizeof(struct B_Actor), &B_ActorG_methods, B_ActorG_GCKIND);
        if (!state)
            return res;
        B_dictD_setitem(state->done, toB_int(state->row_no-1), res);
    }
    res->$next = NULL;
    res->B_Msg = NULL;
    res->$outgoing = NULL;
    res->$newborns = NULL;
    ACTON_STORE(res, res->$waitsfor, $step_deserialize(state));
    res->$consume_hd = (int64_t)$val_deserialize(state);
    ACTON_STORE(res, res->$catcher, $step_deserialize(state));
    atomic_store_explicit(&res->B_Msg_lock, 0, memory_order_relaxed);
    if (res->$affinity > 0)
        res->$affinity = SHARED_RQ;
    return res;
}

////////////////////////////////////////////////////////////////////////////////////////

void $CatcherD___init__($Catcher c, $Cont cont) {
    c->$next = NULL;
    c->$cont = cont;
    c->xval = NULL;
}

bool $CatcherD___bool__($Catcher self) {
  return true;
}

B_str $CatcherD___str__($Catcher self) {
  return $FORMAT("<$Catcher object at %p>", self);
}

void $CatcherD___serialize__($Catcher self, $Serial$state state) {
    $step_serialize(self->$next,state);
    $step_serialize(self->$cont,state);
    $step_serialize(self->xval,state);
}

$Catcher $CatcherD___deserialize__($Catcher self, $Serial$state state) {
    $Catcher res = $DNEW($Catcher,state);
    ACTON_STORE(res, res->$next, $step_deserialize(state));
    ACTON_STORE(res, res->$cont, $step_deserialize(state));
    ACTON_STORE(res, res->xval, $step_deserialize(state));
    return res;
}
///////////////////////////////////////////////////////////////////////////////////////

void $ConstContD___init__($ConstCont $this, $WORD val, $Cont cont) {
    $this->val = val;
    $this->cont = cont;
}

bool $ConstContD___bool__($ConstCont self) {
  return true;
}

B_str $ConstContD___str__($ConstCont self) {
  return $FORMAT("<$ConstCont object at %p>", self);
}

void $ConstContD___serialize__($ConstCont self, $Serial$state state) {
    $step_serialize(self->val,state);
    $step_serialize(self->cont,state);
}

$ConstCont $ConstContD___deserialize__($ConstCont self, $Serial$state state) {
    $ConstCont res = $DNEW($ConstCont,state);
    ACTON_STORE(res, res->val, $step_deserialize(state));
    ACTON_STORE(res, res->cont, $step_deserialize(state));
    return res;
}

$R $ConstContD___call__($ConstCont $this, $WORD _ignore) {
    // Keep continuation chains on the worker trampoline, not the C stack.
    return $R_CONT($this->cont, $this->val);
}

$Cont $CONSTCONT($WORD val, $Cont cont){
    $ConstCont obj = acton_new_gc(sizeof(struct $ConstCont), &$ConstContG_methods, GC_I_NORMAL);
    $ConstContG_methods.__init__(obj, val, cont);
    return ($Cont)obj;
}

////////////////////////////////////////////////////////////////////////////////////////

/*
struct B_MsgG_class B_MsgG_methods = {
    MSG_HEADER,
    0,
    UNASSIGNED,
    NULL,
    NULL,
    B_MsgD___serialize__,
    B_MsgD___deserialize__
};
*/

$R B_ActorD___startup__G_local(B_Actor self, $Cont cont) {
    return $R_CONT(cont, B_None);
}

B_Msg B_ActorD___startup__(B_Actor self) {
    return $COMPLETED(B_None);
}

struct B_ActorG_class B_ActorG_methods = {
    ACTOR_HEADER,
    0,
    UNASSIGNED,
    NULL,
    B_ActorD___init__,
    B_ActorD___serialize__,
    B_ActorD___deserialize__,
    B_ActorD___resume__,
    B_ActorD___cleanup__,
    B_ActorD___startup__,
    B_ActorD___startup__G_local
};

struct $CatcherG_class $CatcherG_methods = {
    CATCHER_HEADER,
    0,
    UNASSIGNED,
    NULL,
    $CatcherD___init__,
    $CatcherD___serialize__,
    $CatcherD___deserialize__
};

struct $ConstContG_class $ConstContG_methods = {
    "$ConstCont",
    0,
    UNASSIGNED,
    NULL,
    $ConstContD___init__,
    $ConstContD___serialize__,
    $ConstContD___deserialize__,
    $ConstContD___call__
};

////////////////////////////////////////////////////////////////////////////////////////


#define MARK_RESULT         NULL
#define MARK_EXCEPTION      ($Cont)1

#define EXCEPTIONAL(m)      (m->$cont == MARK_EXCEPTION)
#define FROZEN(m)           (m->$cont == MARK_RESULT || EXCEPTIONAL(m))

// Atomically add actor "a" to the waiting list of messasge "m" if it is not frozen (and return true),
// else immediately return false.
bool ADD_waiting(B_Actor a, B_Msg m) {
    bool did_add = false;

    assert(m != NULL);

    spinlock_lock(&m->$wait_lock);
    if (!FROZEN(m)) {
        B_Actor next = m->$waiting;
        a->$next = next;
        ACTON_WBAR(a, &a->$next, next);
        m->$waiting = a;
        ACTON_WBAR(m, &m->$waiting, a);
        a->$waitsfor = m;
        ACTON_WBAR(a, &a->$waitsfor, m);
        did_add = true;
    }
    spinlock_unlock(&m->$wait_lock);
    return did_add;
}

// Atomically freeze message "m" using "mark", and return its list of waiting actors.
B_Actor FREEZE_waiting(B_Msg m, $Cont mark) {
    spinlock_lock(&m->$wait_lock);
    m->$cont = mark;
    B_Actor res = m->$waiting;
    m->$waiting = NULL;
    spinlock_unlock(&m->$wait_lock);
    return res;
}

static bool timed_before(struct TimedMsg a, struct TimedMsg b) {
    if (a.msg->$baseline != b.msg->$baseline)
        return a.msg->$baseline < b.msg->$baseline;
    return a.sequence < b.sequence;
}

// Add timed message "m" to the timer queue, at the position given by its
// baseline. The caller holds timerQ_lock.
static void insert_timed(B_Msg m) {
    if (timerQ_len == timerQ_capacity) {
        size_t capacity = timerQ_capacity ? 2 * timerQ_capacity : 64;
        // Copy the queue to a new array and free the old one, as DEQ_timed
        // does when it shrinks the queue. GC_realloc leaves a small old array
        // to the collector with every message still in it, and one stale
        // pointer to that array would keep all of those messages alive, and
        // their actors.
        struct TimedMsg *queue = GC_malloc(capacity * sizeof(*queue));
        if (!queue) {
            log_fatal("Unable to grow timer queue");
            exit(1);
        }
        if (timerQ) {
            memcpy(queue, timerQ, timerQ_len * sizeof(*queue));
            GC_free(timerQ);
        }
        timerQ = queue;
        timerQ_capacity = capacity;
    }
    struct TimedMsg entry = {m, timerQ_sequence++};
    m->$next = NULL;
    size_t pos = timerQ_len++;
    while (pos > 0) {
        size_t parent = (pos - 1) / 2;
        if (!timed_before(entry, timerQ[parent]))
            break;
        // The heap array is a GC object: every moved entry has a barrier
        B_Msg moved = timerQ[parent].msg;
        timerQ[pos] = timerQ[parent];
        ACTON_WBAR(timerQ, &timerQ[pos].msg, moved);
        pos = parent;
    }
    timerQ[pos] = entry;
    ACTON_WBAR(timerQ, &timerQ[pos].msg, m);
}

// Atomically enqueue the timed messages in list "m", linked by $next, onto the
// global timer queue. Returns whether the queue has a new first message.
bool ENQ_timed(B_Msg m) {
    spinlock_lock(&timerQ_lock);
    B_Msg head = timerQ_len ? timerQ[0].msg : NULL;
    while (m) {
        B_Msg next = m->$next;
        insert_timed(m);
        m = next;
    }
    bool new_head = timerQ_len && timerQ[0].msg != head;
    spinlock_unlock(&timerQ_lock);
    return new_head;
}

// Atomically dequeue and return the first message from the global timer-queue if 
// its baseline is less or equal to "now", else return NULL.
B_Msg DEQ_timed(time_t now) {
    spinlock_lock(&timerQ_lock);
    B_Msg res = NULL;
    if (timerQ_len && timerQ[0].msg->$baseline <= now) {
        res = timerQ[0].msg;
        struct TimedMsg entry = timerQ[--timerQ_len];
        // Drop GC references to delivered messages.
        timerQ[timerQ_len] = (struct TimedMsg){0};
        if (timerQ_len) {
            size_t pos = 0;
            while (2 * pos + 1 < timerQ_len) {
                size_t child = 2 * pos + 1;
                if (child + 1 < timerQ_len && timed_before(timerQ[child + 1], timerQ[child]))
                    child++;
                if (!timed_before(timerQ[child], entry))
                    break;
                B_Msg moved = timerQ[child].msg;
                timerQ[pos] = timerQ[child];
                ACTON_WBAR(timerQ, &timerQ[pos].msg, moved);
                pos = child;
            }
            timerQ[pos] = entry;
            ACTON_WBAR(timerQ, &timerQ[pos].msg, entry.msg);
        } else {
            timerQ_sequence = 0;
        }
        if (timerQ_capacity > 64 && timerQ_len <= timerQ_capacity / 4) {
            size_t capacity = timerQ_capacity / 2;
            // GC_realloc may not shrink the allocation.
            struct TimedMsg *queue = GC_malloc(capacity * sizeof(*queue));
            if (queue) {
                memcpy(queue, timerQ, timerQ_len * sizeof(*queue));
                GC_free(timerQ);
                timerQ = queue;
                timerQ_capacity = capacity;
            }
        }
    }
    spinlock_unlock(&timerQ_lock);
    return res;
}

////////////////////////////////////////////////////////////////////////////////////////
char *RTAG_name($RTAG tag) {
    switch (tag) {
        case $RDONE: return "RDONE"; break;
        case $RFAIL: return "RFAIL"; break;
        case $RCONT: return "RCONT"; break;
        case $RWAIT: return "RWAIT"; break;
    }
}
////////////////////////////////////////////////////////////////////////////////////////
$R $DoneD___call__($Cont $this, $WORD val) {
    return $R_DONE(val);
}

bool $DoneD___bool__($Cont self) {
  return true;
}

B_str $DoneD___str__($Cont self) {
  return $FORMAT("<$Done object at %p>", self);
}

void $Done__serialize__($Cont self, $Serial$state state) {
  return;
}

$Cont $Done__deserialize__($Cont self, $Serial$state state) {
  $Cont res = acton_new(sizeof(struct $Cont), &$DoneG_methods, GC_I_NORMAL);
  B_dictD_setitem(state->done, toB_int(state->row_no-1), res);
  return res;
}

struct $ContG_class $DoneG_methods = {
    "$Done",
    0,
    UNASSIGNED,
    NULL,
    $ContD___init__,
    $Done__serialize__,
    $Done__deserialize__,
    $DoneD___call__
};
struct $Cont $Done$instance = {
    &$DoneG_methods
};
////////////////////////////////////////////////////////////////////////////////////////
$R $FailD___call__($Cont $this, $WORD ex) {
    return $R_FAIL(ex);
}

bool $FailD___bool__($Cont self) {
  return true;
}

B_str $FailD___str__($Cont self) {
  return $FORMAT("<$Fail object at %p>", self);
}

void $Fail__serialize__($Cont self, $Serial$state state) {
  return;
}

$Cont $Fail__deserialize__($Cont self, $Serial$state state) {
  $Cont res = acton_new(sizeof(struct $Cont), &$FailG_methods, GC_I_NORMAL);
  B_dictD_setitem(state->done, toB_int(state->row_no-1), res);
  return res;
}

struct $ContG_class $FailG_methods = {
    "$Fail",
    0,
    UNASSIGNED,
    NULL,
    $ContD___init__,
    $Fail__serialize__,
    $Fail__deserialize__,
    $FailD___call__
};
struct $Cont $Fail$instance = {
    &$FailG_methods
};
////////////////////////////////////////////////////////////////////////////////////////
#ifdef ACTON_DB
void dummy_callback(queue_callback_args * qca) { }
void queue_group_message_callback(queue_callback_args * qca) {
//    rtsd_printf("   # There are messages in actor queues for group %d, subscriber %d, status %d\n", (int) qca->group_id, (int) qca->consumer_id, qca->status);
}

void create_db_queue(int64_t key) {
    int minority_status = 0;
    while(!rts_exit) {
        int ret = remote_create_queue_in_txn(MSG_QUEUE, ($WORD)key, &minority_status, NULL, db);
        rtsd_printf("#### Create queue %" PRId64 " returns %d", key, ret);
        if(ret == NO_QUORUM_ERR) {
            sleep(3);
            continue;
        }
        if(ret == 0 || ret == CLIENT_ERR_SUBSCRIPTION_EXISTS)
            break;
    }
}

void init_db_queue(int64_t key) {
    if (db)
        create_db_queue(key);
}

void register_actor(int64_t key) {
    if (db) {
        int status = add_actor_to_membership(key, db);
        assert(status == 0);
    }
}
#endif

struct $SuperG_class ConstructionContextG_methods = {"ConstructionContext", 0, UNASSIGNED, NULL};

static void publish_bootstrap(struct ConstructionContext *ctx);

B_Actor $ConstructionBegin(void) {
    WorkerCtx wctx = GET_WCTX();
    B_Actor parent = GET_SELF();
    struct ConstructionContext *ctx = wctx->construction;
    if (!ctx) {
        ctx = acton_new_gc(sizeof(*ctx), &ConstructionContextG_methods, ACTON_GC_CLASS_KIND);
        ctx->baseline = parent ? parent->B_Msg->$baseline : current_time();
        ACTON_STORE(wctx, wctx->construction, ctx);
    }
    if (ctx->failed)
        $RAISE(ctx->failed);
    ctx->depth++;
    return parent;
}

void $ConstructionRegister(B_Actor actor) {
    struct ConstructionContext *ctx = GET_WCTX()->construction;
    if (ctx) {
        struct ConstructionActor *entry = GC_malloc(sizeof(*entry));
        entry->actor = actor;
        entry->next = ctx->actors;
        ACTON_STORE(ctx, ctx->actors, entry);
    } else {
        INIT_DB_QUEUE(actor->$globkey);
        REGISTER_ACTOR(actor->$globkey);
    }
}

void $InstallFinalizer(void *actor, GC_finalization_proc fn) {
    struct ConstructionContext *ctx = GET_WCTX()->construction;
    if (ctx) {
        for (struct ConstructionActor *entry = ctx->actors; entry; entry = entry->next) {
            if (entry->actor == actor) {
                entry->finalizer = fn;
                return;
            }
        }
        assert(false); // Only newborn actors install a constructor finalizer.
    }
    GC_register_finalizer(actor, fn, NULL, NULL, NULL);
}

B_NoneType $ConstructionEnter(B_Actor actor) {
    SET_SELF(actor);
    return B_None;
}

B_NoneType $ConstructionAbort(B_Actor parent, B_BaseException exception) {
    WorkerCtx wctx = GET_WCTX();
    struct ConstructionContext *ctx = wctx->construction;
    assert(ctx && ctx->depth);
    SET_SELF(parent);
    if (!ctx->failed)
        ACTON_STORE(ctx, ctx->failed, exception);
    if (--ctx->depth == 0)
        ACTON_STORE(wctx, wctx->construction, NULL);
    return B_None;
}

// Lists are in reverse send order, as with an actor's ordinary outbox.
static B_Msg construction_append(B_Msg newer, B_Msg older) {
    if (!newer)
        return older;
    B_Msg tail = newer;
    while (tail->$next)
        tail = tail->$next;
    ACTON_STORE(tail, tail->$next, older);
    return newer;
}

B_NoneType $ConstructionEnd(B_Actor parent) {
    WorkerCtx wctx = GET_WCTX();
    struct ConstructionContext *ctx = wctx->construction;
    assert(ctx && ctx->depth);
    SET_SELF(parent);
    if (--ctx->depth)
        return B_None;
    ACTON_STORE(wctx, wctx->construction, NULL);
    if (ctx->failed)
        $RAISE(ctx->failed);
    for (struct ConstructionActor *entry = ctx->actors; entry; entry = entry->next) {
        INIT_DB_QUEUE(entry->actor->$globkey);
        REGISTER_ACTOR(entry->actor->$globkey);
        if (entry->finalizer)
            GC_register_finalizer(entry->actor, entry->finalizer, NULL, NULL, NULL);
#ifdef ACTON_DB
        if (db && parent) {
            if (!parent->$newborns)
                ACTON_STORE(parent, parent->$newborns, B_listG_new(NULL, NULL));
            B_list_base_append((B_list_base)parent->$newborns, entry->actor);
        }
#endif
    }
    if (!parent) {
        publish_bootstrap(ctx);
        return B_None;
    }
    // Keep earlier parent sends first, then all startup messages, then the
    // ordinary construction sends. No target is scheduled until parent flushes.
    B_Msg messages = construction_append(ctx->messages,
                        construction_append(ctx->startups, parent->$outgoing));
    ACTON_STORE(parent, parent->$outgoing, messages);
    return B_None;
}

// The outer constructor calls this after the complete initializer chain.
B_NoneType $ConstructionStartup(B_Actor actor) {
    if (actor->$class->__startup__ == B_ActorD___startup__)
        return B_None;
    B_Msg message = actor->$class->__startup__(actor);
    struct ConstructionContext *ctx = GET_WCTX()->construction;
    assert(ctx && ctx->messages == message);
    ACTON_STORE(ctx, ctx->messages, message->$next);
    ACTON_STORE(message, message->$next, ctx->startups);
    ACTON_STORE(ctx, ctx->startups, message);
    return B_None;
}

void PUSH_outgoing(B_Actor self, B_Msg m) {
    B_Msg next = self->$outgoing;
    m->$next = next;
    ACTON_WBAR(m, &m->$next, next);
    self->$outgoing = m;
    ACTON_WBAR(self, &self->$outgoing, m);
}

void PUSH_catcher(B_Actor a, $Catcher c) {
    $Catcher next = a->$catcher;
    c->$next = next;
    ACTON_WBAR(c, &c->$next, next);
    a->$catcher = c;
    ACTON_WBAR(a, &a->$catcher, c);
}

$Catcher POP_catcher(B_Actor a) {
    $Catcher c = a->$catcher;
    if (c) {
        $Catcher next = c->$next;
        a->$catcher = next;
        ACTON_WBAR(a, &a->$catcher, next);
        c->$next = NULL;
    }
    return c;
}

B_Msg $COMPLETED($WORD value) {
    return B_MsgG_new(NULL, NULL, 0, value);
}

B_Msg $ASYNC(B_Actor to, $Cont cont) {
    B_Actor self = GET_SELF();
    time_t baseline = 0;
    B_Msg m = B_MsgG_new(to, cont, baseline, &$Done$instance);
    WorkerCtx wctx = GET_WCTX();
    struct ConstructionContext *ctx = wctx ? wctx->construction : NULL;
    if (ctx) {
        m->$baseline = ctx->baseline;
        ACTON_STORE(m, m->$next, ctx->messages);
        ACTON_STORE(ctx, ctx->messages, m);
    } else if (self) {                                  // $ASYNC called by actor code
        m->$baseline = self->B_Msg->$baseline;
        PUSH_outgoing(self, m);
    } else {                                            // $ASYNC called by the event loop
        m->$baseline = current_time();
        if (ENQ_msg(m, to)) {
           int32_t wtid = ENQ_ready(to, stamp_us(now_ns()));
           wake_wt(wtid);
        }
    }
    return m;
}

B_Msg $AFTER(B_float sec, $Cont cont) {
    B_Actor self = GET_SELF();
    rtsd_printf("# AFTER by %" PRId64, self->$globkey);
    time_t baseline = self->B_Msg->$baseline + sec->val * 1000000;
    B_Msg m = B_MsgG_new(self, cont, baseline, &$Done$instance);
    PUSH_outgoing(self, m);
    return m;
}

// Like $AFTER, but the delay counts from the current time instead of from the
// baseline of the message being handled
B_Msg $AFTER_NOW(B_float sec, $Cont cont) {
    B_Actor self = GET_SELF();
    rtsd_printf("# AFTER_NOW by %" PRId64, self->$globkey);
    time_t baseline = current_time() + sec->val * 1000000;
    B_Msg m = B_MsgG_new(self, cont, baseline, &$Done$instance);
    PUSH_outgoing(self, m);
    return m;
}

$R $AWAIT($Cont cont, B_Msg m) {
    return $R_WAIT(cont, m);
}

// Function form of $NEWACTOR for generated Zig code.
B_Actor $newactor(size_t size, $WORD methods, int kind) {
    B_Actor t = acton_new_gc(size, methods, kind);
    $ActorHeaderInit(t);
    $ConstructionRegister(t);
    return t;
}

$R $PUSH_C($Cont cont) {
    B_Actor self = GET_SELF();
    $Catcher c = $NEW($Catcher, cont);
    PUSH_catcher(self, c);
    return $R_CONT(cont, B_True);                   // True indicates the "try" branch
}

B_BaseException $POP_C() {
    B_Actor self = GET_SELF();
    $Catcher c = POP_catcher(self);
    B_BaseException ex = c->xval;
    return ex;
}

void $DROP_C() {
    B_Actor self = GET_SELF();
    POP_catcher(self);
}

// Zig cannot express setjmp's returns-twice semantics. Keep its frame alive
// while the lifted try body runs, just as the C backend does inline.
B_BaseException $sync_try(int (*body)($WORD), $WORD ctx, int *tag) {
    struct JumpBuf frame;
    if ($PUSH(&frame)) {
        *tag = body(ctx);
        return NULL;
    }
    return $POP();
}

B_Actor get_self(void) {
    return GET_SELF();
}

JumpBuf $PUSH_BUF(JumpBuf frame) {
    WorkerCtx wctx = GET_WCTX();
    assert(wctx != NULL);
    frame->prev = wctx->jump_top;
    wctx->jump_top = frame;
    return frame;
}

B_BaseException $POP() {
    WorkerCtx wctx = GET_WCTX();
    assert(wctx != NULL);
    JumpBuf current = wctx->jump_top;
    assert(current != NULL);
    assert(current != &wctx->jump0);    // jump0 belongs to the worker loop, never to a try
    //    assert(current->prev != NULL);
    wctx->jump_top = current->prev;
    return current->xval;
}

void $DROP() {
    WorkerCtx wctx = GET_WCTX();
    assert(wctx != NULL);
    JumpBuf current = wctx->jump_top;
    assert(current != NULL);
    assert(current != &wctx->jump0);    // jump0 belongs to the worker loop, never to a try
    //   (current->prev != NULL);
    wctx->jump_top = current->prev;
}

_Noreturn B_value $RAISE(B_BaseException e) {
    WorkerCtx wctx = GET_WCTX();
    JumpBuf jump = wctx->jump_top;
    jump->xval = e;
    $LONGJMP(jump->buf, 1);
    __builtin_unreachable();
}

#ifdef ACTON_DB
void create_all_actor_queues() {
    for(snode_t * node = HEAD(db->actors); node!=NULL; node=NEXT(node)) {
        create_db_queue((int64_t)node->key);
    }
}

int handle_status_and_schema_mismatch(int ret, int minority_status, int64_t key)
{
    // If schema on any of the DB servers needs updating (based on minority_status), do that.
    // If there was a quorum of healthy servers, we can go on after this, the operation succeeded.
    // If schema was missing on a majority of servers, we'll in addition get NO_QUORUM_ERR, and
    // we also need to retry the operation.
    int queues_created = 0;
    switch(minority_status) {
        case DB_ERR_NO_QUEUE:
        case DB_ERR_NO_CONSUMER:
        case VAL_STATUS_ABORT_SCHEMA: {
            // Schema errs:
//            create_all_actor_queues();
            create_db_queue(key);
            queues_created = 1;
            break;
        }
        case QUEUE_STATUS_READ_INCOMPLETE:
        case QUEUE_STATUS_READ_COMPLETE:
        case DB_ERR_DUPLICATE_CONSUMER:
        case DB_ERR_QUEUE_COMPLETE:
        case DB_ERR_DUPLICATE_QUEUE: {
            // These are OK:
            break;
        }
        default: { // DB_ERR_QUEUE_HEAD_INVALID, DB_ERR_NO_TABLE
            assert(0);
        }
    }

    if(ret == VAL_STATUS_ABORT_SCHEMA && !queues_created) {
//        create_all_actor_queues();
        create_db_queue(key);
    }

    if(ret == NO_QUORUM_ERR) {
        sleep(3);
        return 1;
    }

    return 0;
}
#endif

void reverse_outgoing_queue(B_Actor self) {
    B_Msg prev = NULL;
    B_Msg m = self->$outgoing;
    while (m) {
        B_Msg next = m->$next;
        // An older message now points to a newer one
        m->$next = prev;
        ACTON_WBAR(m, &m->$next, prev);
        prev = m;
        m = next;
    }
    self->$outgoing = prev;
    ACTON_WBAR(self, &self->$outgoing, prev);
}

#ifdef ACTON_DB
// Send all buffered messages of the sender to global DB queues in a single txn, and retry it until success
// Leaves no side effects in local queues if txns need to abort
// Assumes the actor's outgoing queue has already been reversed in FIFO order
void FLUSH_outgoing_db(B_Actor self, time_t baseline, uuid_t *txnid) {
    rtsd_printf("#### FLUSH_outgoing messages from %" PRId64 " to DB queues", self->$globkey);
    B_Msg m = self->$outgoing;
    while (m) {
        int64_t dest = (m->$baseline == baseline)? m->$to->$globkey : 0;
        int ret = 0, minority_status = 0;
        while(!rts_exit) {
            ret = remote_enqueue_in_txn(($WORD*)&m->$globkey, 1, NULL, 0, MSG_QUEUE, (WORD)dest, &minority_status, txnid, db);
            if (dest) {
                    rtsd_printf("   # enqueue msg %" PRId64 " to queue %" PRId64 " returns %d, minority_status=%d", m->$globkey, dest, ret, minority_status);
            } else {
                    rtsd_printf("   # enqueue msg %" PRId64 " to TIMER_QUEUE returns %d, minority_status=%d", m->$globkey, ret, minority_status);
            }
            if(!handle_status_and_schema_mismatch(ret, minority_status, dest))
                break;
        }
        m = m->$next;
    }
}
#endif

// Actually send all buffered messages of the sender, using internal queues only
// Assumes the actor's outgoing queue has already been reversed in FIFO order
// The actors this makes ready get ready_us as their ready stamp.
void FLUSH_outgoing_local(B_Actor self, time_t baseline, uint32_t ready_us) {
    rtsd_printf("#### FLUSH_outgoing messages from %" PRId64 " to RTS-internal queues", self->$globkey);
    B_Msg m = self->$outgoing;
    self->$outgoing = NULL;
    // The timed messages, in the order they were sent
    B_Msg timed = NULL, last = NULL;
    while (m) {
        B_Msg next = m->$next;
        m->$next = NULL;
        if (m->$baseline == baseline) {
            B_Actor to = m->$to;
            if (ENQ_msg(m, to)) {
                ENQ_ready(to, ready_us);
            }
        } else if (last) {
            ACTON_STORE(last, last->$next, m);
            last = m;
        } else {
            timed = last = m;
        }
        m = next;
    }
    // Queue the timed messages all at once, after the others. Thread 0
    // delivers a timed message as soon as it is in the timer queue and due,
    // so timed messages that are already due then go out in the order of
    // their due times.
    if (timed && ENQ_timed(timed))
        reset_timeout();
}

// Get the due time of the first timed message. Returns false if there is
// none.
bool next_timeout(time_t *due) {
    spinlock_lock(&timerQ_lock);
    bool found = timerQ_len > 0;
    if (found)
        *due = timerQ[0].msg->$baseline;
    spinlock_unlock(&timerQ_lock);
    return found;
}

// Deliver the first timed message if it is due at time now. Returns
// whether there was one.
bool handle_timeout(time_t now) {
    B_Msg m = DEQ_timed(now);
    if (m) {
        rtsd_printf("## Dequeued timed msg with baseline %" PRId64 " (now is %" PRId64 ")", (int64_t)m->$baseline, (int64_t)now);
        if (ENQ_msg(m, m->$to)) {
            int32_t wtid = ENQ_ready(m->$to, stamp_us(now_ns()));
            wake_wt(wtid);
        }
#ifdef ACTON_DB
        if (db) {
                int success = 0;
                while(!success && !rts_exit)
                {
                uuid_t *txnid = remote_new_txn(db);
                if(txnid == NULL)
                    continue;
                timer_consume_hd++;

                int64_t key = TIMER_QUEUE;
                snode_t *m_start, *m_end;
                int entries_read = 0, minority_status = 0;
                int64_t read_head = -1;

                int ret0 = remote_read_queue_in_txn(($WORD)db->local_rts_id, 0, 0, MSG_QUEUE, ($WORD)key, 1, &entries_read, &read_head, &m_start, &m_end, &minority_status, NULL, db);
                rtsd_printf("   # dummy read msg from TIMER_QUEUE returns %d, entries read: %d", ret0, entries_read);
                if(handle_status_and_schema_mismatch(ret0, minority_status, key))
                    continue;

                int ret1 = remote_consume_queue_in_txn(($WORD)db->local_rts_id, 0, 0, MSG_QUEUE, ($WORD)key, read_head, &minority_status, txnid, db);
                rtsd_printf("   # consume msg %" PRId64 " from TIMER_QUEUE returns %d", m->$globkey, ret1);
                if(handle_status_and_schema_mismatch(ret1, minority_status, key))
                    continue;

                int ret2 = remote_enqueue_in_txn(($WORD*)&m->$globkey, 1, NULL, 0, MSG_QUEUE, (WORD)m->$to->$globkey, &minority_status, txnid, db);
                rtsd_printf("   # (timed) enqueue msg %" PRId64 " to queue %" PRId64 " returns %d", m->$globkey, m->$to->$globkey, ret2);
                if(handle_status_and_schema_mismatch(ret2, minority_status, key))
                    continue;

                int ret3 = remote_commit_txn(txnid, &minority_status, db);
                rtsd_printf("############## Commit returned %d, minority_status %d", ret3, minority_status);
                if(handle_status_and_schema_mismatch(ret3, minority_status, key))
                    continue;
                if(ret3 == VAL_STATUS_COMMIT)
                    success = 1;
                }
        }
#endif
    }
    return m != NULL;
}

////////////////////////////////////////////////////////////////////////////////////////

B_dict globdict = NULL;

$WORD try_globdict($WORD w) {
    int64_t key = (int64_t)w;
    $WORD obj = B_dictD_get(globdict, toB_int(key), NULL);
    return obj;
}

#ifdef ACTON_DB
int64_t read_queued_msg(int64_t key, int64_t *read_head) {
    snode_t *m_start, *m_end;
    int entries_read = 0, minority_status = 0, ret = 0;
    
    while(!rts_exit) {
        ret = remote_read_queue_in_txn(($WORD)db->local_rts_id, 0, 0, MSG_QUEUE, ($WORD)key,
                                           1, &entries_read, read_head, &m_start, &m_end, &minority_status, NULL, db);
        rtsd_printf("   # read msg from queue %" PRId64 " returns %d, entries read: %d, minority_status: %d", key, ret, entries_read, minority_status);
        if(!handle_status_and_schema_mismatch(ret, minority_status, key))
            break;
    }

    if (!entries_read)
        return 0;
    db_row_t *r = (db_row_t*)m_start->value;
    rtsd_printf("# r %p, key: %" PRId64 ", cells: %p, columns: %p, no_cols: %d, blobsize: %d", r, (int64_t)r->key, r->cells, r->column_array, r->no_columns, r->last_blob_size);
    return (int64_t)r->column_array[0];
}
#endif

typedef struct BlobHd {           // C.f. $ROW
    int class_id;
    int blob_size;
} BlobHd;

$ROW extract_row($WORD *blob, size_t blob_size) {
    int words_left = blob_size / sizeof($WORD);
    if (words_left == 0)
        return NULL;
    BlobHd* head = (BlobHd*)blob;
    $ROW fst = GC_malloc(sizeof(struct $ROW) + head->blob_size*sizeof($WORD));
    $ROW row = fst;
    while (!rts_exit) {
        int64_t size = 1 + head->blob_size;
        memcpy(&row->class_id, blob, size*sizeof($WORD));
        blob += size;
        words_left -= size;
        if (words_left == 0)
            break;
        head = (BlobHd*)blob;
        // Each row is filled while a local holds it
        $ROW next = GC_malloc(sizeof(struct $ROW) + head->blob_size*sizeof($WORD));
        row->next = next;
        row = next;
    };
    row->next = NULL;
    return fst;
}

void print_rows($ROW row) {
#ifdef DEV
    if (!rts_debug)
        return;
    int n = 0;
    while (row) {
        char b[1024];
        size_t len = 0;
        for (int i = 0; i < row->blob_size && len < sizeof(b); i++)
            len += snprintf(b+len, sizeof(b)-len, "%" PRId64 " ", (int64_t)(intptr_t)row->blob[i]);
        if (len < sizeof(b))
            snprintf(b+len, sizeof(b)-len, ".");

        log_debug("--- %2d: class_id %6d, blob_size: %3d, blob: %s", n, row->class_id, row->blob_size, b);
        n++;
        row = row->next;
    }
#endif
}

void print_msg(B_Msg m) {
    rtsd_printf("==== Message %p", m);
    rtsd_printf("     next: %p", m->$next);
    rtsd_printf("     to: %p", m->$to);
    rtsd_printf("     cont: %p", m->$cont);
    rtsd_printf("     waiting: %p", m->$waiting);
    rtsd_printf("     baseline: %" PRId64, (int64_t)m->$baseline);
    rtsd_printf("     value: %p", m->value);
    rtsd_printf("     globkey: %" PRId64, m->$globkey);
}

void print_actor(B_Actor a) {
    rtsd_printf("==== Actor %p", a);
    rtsd_printf("     next: %p", a->$next);
    rtsd_printf("     msg: %p", a->B_Msg);
    rtsd_printf("     outgoing: %p", a->$outgoing);
    rtsd_printf("     waitsfor: %p", a->$waitsfor);
    rtsd_printf("     consume_hd: %" PRId64, a->$consume_hd);
    rtsd_printf("     catcher: %p", a->$catcher);
    rtsd_printf("     globkey: %" PRId64, a->$globkey);
}

#ifdef ACTON_DB
void deserialize_system(snode_t *actors_start) {
    rtsd_printf("Deserializing system");
    queue_callback * gqc = get_queue_callback(queue_group_message_callback);
    int ret = 0,  minority_status = 0, no_items = 0;
    rtsd_printf("### remote_subscribe_group(consumer_id = %d, group_id = %d)\n", (int) db->local_rts_id, (int) db->local_rts_id);
    while(!rts_exit) {
        ret = remote_subscribe_group((WORD) db->local_rts_id, NULL, NULL, (WORD) db->local_rts_id, gqc, &minority_status, db);
        if(!handle_status_and_schema_mismatch(ret, minority_status, 0))
            break;
    }
    snode_t *msgs_start, *msgs_end;
    while(!rts_exit) {
        ret = remote_read_full_table_in_txn(&msgs_start, &msgs_end, MSGS_TABLE, &no_items, &minority_status, NULL, db);
        if(!handle_status_and_schema_mismatch(ret, minority_status, 0))
            break;
    }
    
    globdict = $NEW(B_dict,(B_Hashable)B_HashableD_intG_witness,NULL,NULL);

    int64_t min_key = 0;

    rtsd_printf("#### Msg allocation:");
    for(snode_t * node = msgs_start; node!=NULL; node=NEXT(node)) {
        db_row_t* r = (db_row_t*) node->value;
        rtsd_printf("# r %p, key: %" PRId64 ", cells: %p, columns: %p, no_cols: %d, blobsize: %d", r, (int64_t)r->key, r->cells, r->column_array, r->no_columns, r->last_blob_size);
        int64_t key = (int64_t)r->key;
        if (r->cells) {
            db_row_t* r2 = (HEAD(r->cells))->value;
            rtsd_printf("# r2 %p, key: %" PRId64 ", cells: %p, columns: %p, no_cols: %d, blobsize: %d", r2, (int64_t)r2->key, r2->cells, r2->column_array, r2->no_columns, r2->last_blob_size);
            BlobHd *head = (BlobHd*)r2->column_array[0];
            B_Msg msg = (B_Msg)$GET_METHODS(head->class_id)->__deserialize__(NULL, NULL);
            msg->$globkey = key;
            B_dictD_setitem(globdict, to$int(key), msg);
            rtsd_printf("# Allocated Msg %p = %" PRId64 " of class %s = %d", msg, msg->$globkey, msg->$class->$name, msg->$class->$class_id);
            if (key < min_key)
                min_key = key;
        }
    }
    rtsd_printf("#### Actor allocation:");
    for(snode_t * node = actors_start; node!=NULL; node=NEXT(node)) {
        db_row_t* r = (db_row_t*) node->value;
        rtsd_printf("# r %p, key: %" PRId64 ", cells: %p, columns: %p, no_cols: %d, blobsize: %d", r, (int64_t)r->key, r->cells, r->column_array, r->no_columns, r->last_blob_size);
        int64_t key = (int64_t)r->key;
        if (r->cells) {
            db_row_t* r2 = (HEAD(r->cells))->value;
            rtsd_printf("# r2 %p, key: %" PRId64 ", cells: %p, columns: %p, no_cols: %d, blobsize: %d", r2, (int64_t)r2->key, r2->cells, r2->column_array, r2->no_columns, r2->last_blob_size);
            BlobHd *head = (BlobHd*)r2->column_array[0];
            B_Actor act = (B_Actor)$GET_METHODS(head->class_id)->__deserialize__(NULL, NULL);
            act->$globkey = key;
            B_dictD_setitem(globdict, to$int(key), act);
            rtsd_printf("# Allocated Actor %p = %" PRId64 " of class %s = %d", act, act->$globkey, act->$class->$name, act->$class->$class_id);
            if (key < min_key)
                min_key = key;
        }
        register_actor(key);
    }
    start_keys(min_key <= FIRST_KEY ? min_key - 1 : FIRST_KEY);

    rtsd_printf("#### Msg contents:");
    for(snode_t * node = msgs_start; node!=NULL; node=NEXT(node)) {
        db_row_t* r = (db_row_t*) node->value;
        int64_t key = (int64_t)r->key;
        if (r->cells) {
            db_row_t* r2 = (HEAD(r->cells))->value;
            $WORD *blob = ($WORD*)r2->column_array[0];
            int blob_size = r2->last_blob_size;
            $ROW row = extract_row(blob, blob_size);
            B_Msg msg = (B_Msg)B_dictD_get(globdict, to$int(key), NULL);
            rtsd_printf("####### Deserializing msg %p = %" PRId64 " of class %s = %d", msg, msg->$globkey, msg->$class->$name, msg->$class->$class_id);
            print_rows(row);
            $glob_deserialize(($Serializable)msg, row, try_globdict);
            print_msg(msg);
        }
    }

    rtsd_printf("#### Actor contents:");
    for(snode_t * node = actors_start; node!=NULL; node=NEXT(node)) {
        db_row_t* r = (db_row_t*) node->value;
        int64_t key = (int64_t)r->key;
        if (r->cells) {
            db_row_t* r2 = (HEAD(r->cells))->value;
            $WORD *blob = ($WORD*)r2->column_array[0];
            int blob_size = r2->last_blob_size;
            $ROW row = extract_row(blob, blob_size);
            B_Actor act = (B_Actor)B_dictD_get(globdict, to$int(key), NULL);
            rtsd_printf("####### Deserializing actor %p = %" PRId64 " of class %s = %d", act, act->$globkey, act->$class->$name, act->$class->$class_id);
            print_rows(row);
            $glob_deserialize(($Serializable)act, row, try_globdict);

            B_Msg m = act->$waitsfor;
            if (m && !FROZEN(m)) {
                ADD_waiting(act, m);
                rtsd_printf("# Adding Actor %" PRId64 " to wait for Msg %" PRId64, act->$globkey, m->$globkey);
            }
            else {
                act->$waitsfor = NULL;
            }

            rtsd_printf("#### Reading msgs queue %" PRId64 " contents:", key);
            int64_t prev_read_head = -1; //, prev_consume_head = -1;
            int ret = 0, minority_status = 0;
            while (!rts_exit) {
                    int64_t msg_key = read_queued_msg(key, &prev_read_head);
                if (!msg_key)
                    break;
                m = B_dictD_get(globdict, to$int(msg_key), NULL);
                rtsd_printf("# Adding Msg %" PRId64 " to Actor %" PRId64, m->$globkey, act->$globkey);
                ENQ_msg(m, act);
            }
            if (act->B_Msg && !act->$waitsfor) {
                ENQ_ready(act, stamp_us(now_ns()));
                rtsd_printf("# Adding Actor %" PRId64 " to the readyQ", act->$globkey);
            }
            print_actor(act);
        }
    }

    rtsd_printf("#### Actor resume:");
    for(snode_t * node = actors_start; node!=NULL; node=NEXT(node)) {
        db_row_t* r = (db_row_t*) node->value;
        int64_t key = (int64_t)r->key;
        B_Actor act = (B_Actor)B_dictD_get(globdict, to$int(key), NULL);
        rtsd_printf("####### Resuming actor %p = %" PRId64 " of class %s = %d", act, act->$globkey, act->$class->$name, act->$class->$class_id);
        act->$class->__resume__(act);
    }

    rtsd_printf("#### Reading timer queue contents:");
    time_t now = current_time();
    int64_t prev_read_head = -1;
    while(!rts_exit) {
        int64_t msg_key = read_queued_msg(TIMER_QUEUE, &prev_read_head);
        if (!msg_key)
            break;
        B_Msg m = B_dictD_get(globdict, to$int(msg_key), NULL);
        if (m->$baseline < now)
            m->$baseline = now;
        rtsd_printf("# Adding Msg %" PRId64 " to the timerQ", m->$globkey);
        m->$next = NULL;
        ENQ_timed(m);
    }

    env_actor  = (B_Env)B_dictD_get(globdict, to$int(ENV_KEY), NULL);
    root_actor = (B_Actor)B_dictD_get(globdict, to$int(ROOT_KEY), NULL);
    globdict = NULL;
    rtsd_printf("System deserialized");
}
#endif

$WORD try_globkey($WORD obj) {
    $SerializableG_class c = (($Serializable)obj)->$class;
    if (c->$class_id == MSG_ID) {
        int64_t key = ((B_Msg)obj)->$globkey;
        return ($WORD)key;
    } else if (c->$class_id == ACTOR_ID || c->$superclass && c->$superclass->$class_id == ACTOR_ID) {
        int64_t key = ((B_Actor)obj)->$globkey;
        return ($WORD)key;
    }
    return 0;
}

int64_t $total_rowsize($ROW r) {        // In words
    int64_t size = 0;
    while (r) {
        size += 1 + r->blob_size;       // Two ints == one $WORD
        r = r->next;
    }
    return size;
}

#ifdef ACTON_DB
void insert_row(int64_t key, size_t total, $ROW row, $WORD table, uuid_t *txnid) {
    $WORD column[2] = {($WORD)key, 0};
    $WORD blob[total];
    $WORD *p = blob;
    int row_no = 0;
    while (row) {
        //printf("   # row %d: class %d, blob_size %d\n", row_no, row->class_id, row->blob_size);
        int64_t size = 1 + row->blob_size;
        memcpy(p, &row->class_id, size*sizeof($WORD));
        row_no++;
        p += size;
        row = row->next;
    }
    BlobHd *end = (BlobHd*)p;

#ifdef DEV
    if (rts_debug) {
        char b[1024];
        size_t len = 0;
        for (size_t i = 0; i < total && len < sizeof(b); i++)
            len += snprintf(b+len, sizeof(b)-len, "%" PRIu64 " ", (uint64_t)(uintptr_t)blob[i]);
        if (len < sizeof(b))
            snprintf(b+len, sizeof(b)-len, ".");
        log_debug("## Built blob, size: %" PRIu64 ", blob: %s", (uint64_t)total, b);
    }
#endif

    //printf("\n## Sanity check extract row:\n");
    //$ROW row1 = extract_row(blob, total*sizeof($WORD));
    //print_rows(row1);
    int ret = 0, minority_status = 0;
    while(!rts_exit) {
        ret = remote_insert_in_txn(column, 2, 1, 1, blob, total*sizeof($WORD), table, &minority_status, txnid, db);
        rtsd_printf("   # insert to table %" PRId64 ", row %" PRId64 ", returns %d", (int64_t)table, key, ret);
        if(!handle_status_and_schema_mismatch(ret, minority_status, 0))
            break;
    }
}

void serialize_msg(B_Msg m, uuid_t *txnid) {
    rtsd_printf("#### Serializing Msg %" PRId64, m->$globkey);
    $ROW row = $glob_serialize(($Serializable)m, try_globkey);
    print_rows(row);
    insert_row(m->$globkey, $total_rowsize(row), row, MSGS_TABLE, txnid);
}

void serialize_actor(B_Actor a, uuid_t *txnid) {
    rtsd_printf("#### Serializing Actor %" PRId64, a->$globkey);
    $ROW row = $glob_serialize(($Serializable)a, try_globkey);
    print_rows(row);
    insert_row(a->$globkey, $total_rowsize(row), row, ACTORS_TABLE, txnid);

    B_Msg out = a->$outgoing;
    while (out) {
        serialize_msg(out, txnid);
        out = out->$next;
    }
}

// A constructor need not send its actor a message. Save its initial state
// with the parent before any construction output becomes runnable.
void serialize_newborns(B_Actor parent, uuid_t *txnid) {
    B_list actors = parent->$newborns;
    if (actors)
        for (int64_t i = 0; i < actors->length; i++)
            serialize_actor((B_Actor)actors->data[i], txnid);
}
#endif

// The root's outbox holds all bootstrap output until every initialized actor
// and queued message has been persisted. No worker is running yet.
static void publish_bootstrap(struct ConstructionContext *ctx) {
    ACTON_STORE(root_actor, root_actor->$outgoing,
                construction_append(ctx->messages, ctx->startups));
    reverse_outgoing_queue(root_actor);
#ifdef ACTON_DB
    if (db) {
        int success = 0;
        while (!success && !rts_exit) {
            uuid_t *txnid = remote_new_txn(db);
            if (txnid == NULL)
                continue;
            for (struct ConstructionActor *entry = ctx->actors; entry; entry = entry->next)
                serialize_actor(entry->actor, txnid);
            FLUSH_outgoing_db(root_actor, ctx->baseline, txnid);
            int minority_status = 0;
            int ret = remote_commit_txn(txnid, &minority_status, db);
            if (handle_status_and_schema_mismatch(ret, minority_status, root_actor->$globkey))
                continue;
            if (ret == VAL_STATUS_COMMIT)
                success = 1;
        }
        if (!success)
            return;
    }
#endif
    FLUSH_outgoing_local(root_actor, ctx->baseline, stamp_us(now_ns()));
}

// Writes the bytes of s to f. Out of line, so that the cursor is not in the
// frame of print_unhandled_exception, whose calls allocate.
static __attribute__((noinline)) void write_str_leaves(FILE *f, B_str s) {
    act_chunks it;
    actStrChunks(&it, s);
    const unsigned char *p;
    int64_t n;
    while (actChunkNext(&it, &p, &n))
        fwrite(p, 1, (size_t)n, f);
}

// Prints a line to stderr: a header that fmt and the arguments after it make,
// like printf, and then the str of an unhandled exception. The str is written
// by its length, so that a NUL in it does not end it, and the line in one
// write, so that output from other threads does not come in between.
static void print_unhandled_exception(B_BaseException exception, const char *fmt, ...) {
    B_str msg = B_exception_str(exception);
    va_list ap;
    va_start(ap, fmt);
    int header_len = vsnprintf(NULL, 0, fmt, ap);
    va_end(ap);
    char *buf = NULL;
    size_t len = 0;
    if (header_len >= 0) {
        len = (size_t)header_len + (size_t)msg->nbytes + 1;
        buf = malloc(len);
    }
    if (buf == NULL) {
        va_start(ap, fmt);
        vfprintf(stderr, fmt, ap);
        va_end(ap);
        write_str_leaves(stderr, msg);
        fputc('\n', stderr);
        return;
    }
    // vsnprintf ends the header with a NUL, which the str or the newline
    // then overwrites
    va_start(ap, fmt);
    vsnprintf(buf, (size_t)header_len + 1, fmt, ap);
    va_end(ap);
    actStrCopyTo((unsigned char *)buf + header_len, msg);
    buf[len - 1] = '\n';
    fwrite(buf, 1, len, stderr);
    free(buf);
}

void BOOTSTRAP(int argc, char *argv[]) {
    B_list args = B_listG_new(NULL,NULL);
    B_SequenceD_list wit = B_SequenceD_listG_witness;
    for (int i=0; i< argc; i++)
        wit->$class->append(wit,args,actStrFromCStringCopy(argv[i]));

    // Bootstrap has no parent actor or incoming message. Env, root and their
    // descendants share one construction context, published only on success.
    WorkerCtx wctx = get_wctx();
    assert(GET_SELF() == NULL);
    $ConstructionBegin();
    struct JumpBuf frame;
    if ($PUSH(&frame)) {
        // Reserve the fixed identities before either initializer allocates
        // descendants, which use this worker's ordinary key sequence.
        int64_t key_next = wctx->key_next;
        wctx->key_next = ENV_KEY;
        env_actor = $NEWACTOR(B_Env);
        env_actor->$affinity = 0;
        wctx->key_next = ROOT_KEY;
        root_actor = $ROOT();
        wctx->key_next = key_next;

        $ConstructionEnter((B_Actor)env_actor);
        env_actor->$class->__init__(env_actor, B_WorldCapG_new(), args, num_wthreads, B__EnvCapG_new());
        $ConstructionStartup((B_Actor)env_actor);
        $ConstructionEnter(root_actor);
        typedef B_NoneType (*ROOT__init__t)(B_Actor, B_Env);
        ((ROOT__init__t)root_actor->$class->__init__)(root_actor, env_actor);
        $ConstructionStartup(root_actor);
        $ConstructionEnd(NULL);
        $DROP();
    } else {
        B_BaseException exception = $POP();
        if (wctx->construction)
            $ConstructionAbort(NULL, exception);
        print_unhandled_exception(exception, "Unhandled exception during actor construction at startup:\n  ");
        exit(EXIT_FAILURE);
    }
}

// Deliver the messages in the $outgoing queue of actor "current", which
// finished message m, after committing its state when there is a database.
// The actors this makes ready get ready_us as their ready stamp.
void save_actor_state(B_Actor current, B_Msg m, uint32_t ready_us) {
#ifdef ACTON_DB
            if (db) {
                int success = 0;
                reverse_outgoing_queue(current);
                while(!success && !rts_exit) {
                    uuid_t * txnid = remote_new_txn(db);
                    if(txnid == NULL)
                        continue;
                    current->$consume_hd++;
                    serialize_actor(current, txnid);
                    serialize_newborns(current, txnid);
                    FLUSH_outgoing_db(current, current->B_Msg->$baseline, txnid);
                    serialize_msg(current->B_Msg, txnid);

                    int64_t key = current->$globkey;
                    snode_t *m_start, *m_end;
                    int entries_read = 0, minority_status = 0;
                    int64_t read_head = -1;

                    int ret0 = remote_read_queue_in_txn(($WORD) db->local_rts_id, 0, 0, MSG_QUEUE, ($WORD)key, 1, &entries_read, &read_head, &m_start, &m_end, &minority_status, NULL, db);
                    rtsd_printf("   # dummy read msg from queue %" PRId64 " returns %d, entries read: %d", key, ret0, entries_read);
                    if(handle_status_and_schema_mismatch(ret0, minority_status, key))
                        continue;

                    int ret1 = remote_consume_queue_in_txn(($WORD) db->local_rts_id, 0, 0, MSG_QUEUE, ($WORD)key, read_head, &minority_status, txnid, db);
                    rtsd_printf("   # consume msg %" PRId64 " from queue %" PRId64 " returns %d", m->$globkey, key, ret1);
                    if(handle_status_and_schema_mismatch(ret1, minority_status, key))
                        continue;

                    int ret2 = remote_commit_txn(txnid, &minority_status, db);
                    rtsd_printf("############## Commit returned %d, minority_status %d", ret2, minority_status);
                    if(handle_status_and_schema_mismatch(ret2, minority_status, key))
                        continue;
                    if(ret2 == VAL_STATUS_COMMIT)
                        success = 1;
                }
                if (success)
                    ACTON_STORE(current, current->$newborns, NULL);
                FLUSH_outgoing_local(current, current->B_Msg->$baseline, ready_us);
            } else {
#endif
                reverse_outgoing_queue(current);
                FLUSH_outgoing_local(current, current->B_Msg->$baseline, ready_us);
#ifdef ACTON_DB
            }
#endif
}

////////////////////////////////////////////////////////////////////////////////////////

void main_stop_cb(uv_async_t *ev) {
    uv_stop(uv_loops[0]);
}


// Timer for the timed message queue, on thread 0's event loop.
//
// The queue's first message is due at a time in microseconds on the
// runtime's clock, current_time(). Thread 0 delivers a message only when its
// due time is at or before current_time() (handle_timeout()), so no message
// is delivered before its due time on that clock. The timer counts on the
// same clock, so it wakes thread 0 when the first message is due.
//
// libuv's timers count whole milliseconds: waiting for a message less than a
// millisecond away would take a busy loop, and rounding would make it up to a
// millisecond late. On Linux and macOS a kernel timer wakes the event loop
// instead; the loop polls the timer's file descriptor, a timerfd or a kqueue
// holding one EVFILT_TIMER. init_clock() creates the timerfd on the runtime's
// clock, and timer_set() sets it to the due time. A kqueue timer set to an
// absolute time in microseconds waits for a wall clock time, so timer_set()
// sets the kqueue timer to the time left until the due time instead, which
// the kernel counts on mach continuous time, the runtime's clock. Elsewhere a
// libuv timer is set to the time left, rounded up to whole milliseconds,
// which libuv counts on the runtime's clock. It fires when the platform's
// wait returns, which on Windows can take a scheduler tick, so timers there
// are late by up to that.
//
// CLOCK_BOOTTIME and mach continuous time keep counting while the system
// sleeps, so a timer that comes due during a sleep fires when the system
// wakes. Where the runtime's clock stops while the system sleeps, as
// CLOCK_MONOTONIC does on Linux, a timer that is pending during a sleep fires
// later by as long as the system slept.
#if defined(__linux__)
#include <sys/timerfd.h>
#define KERNEL_TIMER
#elif defined(__APPLE__)
#include <sys/event.h>
#define KERNEL_TIMER
#endif

void arm_timer_ev();
void check_uv_fatal(int status, char msg[]);

// Deliver every timed message that is due, then set the timer for the next
static void timer_fire(void) {
    time_t now = current_time();
    while (handle_timeout(now))
        ;
    arm_timer_ev();
}

#ifdef KERNEL_TIMER
static int timer_fd = -1;
static uv_poll_t timer_poll;

static void timer_poll_cb(uv_poll_t *handle, int status, int events) {
#if defined(__linux__)
    uint64_t expirations;
    while (read(timer_fd, &expirations, sizeof(expirations)) > 0)
        ;
#else
    struct kevent kev;
    struct timespec zero = {0, 0};
    while (kevent(timer_fd, NULL, 0, &kev, 1, &zero) > 0)
        ;
#endif
    timer_fire();
}

static void timer_init(uv_loop_t *loop) {
    // On Linux, init_clock() has created the timerfd
#if defined(__APPLE__)
    timer_fd = kqueue();
    if (timer_fd < 0) {
        log_fatal("Unable to create timer: %s", strerror(errno));
        exit(1);
    }
#endif
    check_uv_fatal(uv_poll_init(loop, &timer_poll, timer_fd), "Error initializing timer poll: ");
    check_uv_fatal(uv_poll_start(&timer_poll, UV_READABLE, timer_poll_cb), "Error starting timer poll: ");
}

// Set the timer to fire at due (microseconds, at least 1). A due time in
// the past fires at once.
static void timer_set(time_t due) {
#if defined(__linux__)
    struct itimerspec its = {0};
    its.it_value.tv_sec = due / 1000000;
    its.it_value.tv_nsec = (due % 1000000) * 1000;
    if (timerfd_settime(timer_fd, TFD_TIMER_ABSTIME, &its, NULL) != 0) {
        log_fatal("Unable to set timer: %s", strerror(errno));
        exit(1);
    }
#else
    // The time left, or 1 microsecond for a due time in the past
    time_t now = current_time();
    time_t wait_us = due > now ? due - now : 1;
    // The kernel rejects a wait that overflows in nanoseconds
    if (wait_us > INT64_MAX / 1000)
        wait_us = INT64_MAX / 1000;
    struct kevent kev;
    // NOTE_CRITICAL: coalesce as little as possible with other timers.
    // NOTE_MACH_CONTINUOUS_TIME: count the wait on mach continuous time, the
    // runtime's clock, which keeps counting while the system sleeps.
    EV_SET(&kev, 1, EVFILT_TIMER, EV_ADD | EV_ONESHOT,
           NOTE_USECONDS | NOTE_CRITICAL | NOTE_MACH_CONTINUOUS_TIME, wait_us, NULL);
    int r;
    while ((r = kevent(timer_fd, &kev, 1, NULL, 0, NULL)) != 0 && errno == EINTR)
        ;
    if (r != 0) {
        log_fatal("Unable to set timer: %s", strerror(errno));
        exit(1);
    }
#endif
}

static void timer_stop(void) {
#if defined(__linux__)
    // An all-zero value disarms
    struct itimerspec its = {0};
    if (timerfd_settime(timer_fd, 0, &its, NULL) != 0) {
        log_fatal("Unable to stop timer: %s", strerror(errno));
        exit(1);
    }
#else
    struct kevent kev;
    EV_SET(&kev, 1, EVFILT_TIMER, EV_DELETE, 0, 0, NULL);
    // Deleting a timer that has already fired fails with ENOENT, harmlessly
    kevent(timer_fd, &kev, 1, NULL, 0, NULL);
#endif
}
#else
static uv_timer_t timer_ev;

static void timer_cb(uv_timer_t *ev) {
    timer_fire();
}

static void timer_init(uv_loop_t *loop) {
    check_uv_fatal(uv_timer_init(loop, &timer_ev), "Error initializing timer: ");
}

// Set the timer to fire at due (microseconds, at least 1)
static void timer_set(time_t due) {
    // Round up to whole milliseconds, the resolution of libuv timers. libuv
    // counts the timeout from its cached loop time, so update that first.
    uv_update_time(timer_ev.loop);
    long long int offset = (due - current_time() + 999) / 1000;
    if (offset < 0)
        offset = 0;
    check_uv_fatal(uv_timer_start(&timer_ev, timer_cb, offset, 0), "Unable to set timer: ");
}

static void timer_stop(void) {
    uv_timer_stop(&timer_ev);
}
#endif

// Choose the runtime's clock (current_time()). On Linux it must be a clock
// that a timerfd can count on, so this also creates the timerfd. Called at the
// start of main(), before anything reads current_time().
static void init_clock(void) {
#if defined(__linux__)
    // Kernels that do not support CLOCK_BOOTTIME for a timerfd reject it
    // with EINVAL
    timer_fd = timerfd_create(CLOCK_BOOTTIME, TFD_NONBLOCK | TFD_CLOEXEC);
    if (timer_fd < 0 && errno == EINVAL) {
        rts_clock = CLOCK_MONOTONIC;
        timer_fd = timerfd_create(CLOCK_MONOTONIC, TFD_NONBLOCK | TFD_CLOEXEC);
    }
    if (timer_fd < 0) {
        log_fatal("Unable to create timer: %s", strerror(errno));
        exit(1);
    }
#elif defined(__APPLE__)
    mach_timebase_info(&rts_timebase);
#endif
}

void main_wake_cb(uv_async_t *ev) {
    // Wäjky-päjky
    arm_timer_ev();
}

void arm_timer_ev() {
    time_t due;
    if (!next_timeout(&due))
        timer_stop();
    else
        // A baseline can be before the clock's zero, which the timerfd
        // rejects; any time in the past fires at once
        timer_set(due < 1 ? 1 : due);
}

void wt_stop_cb(uv_async_t *ev) {
    WorkerCtx wctx = GET_WCTX();
    uv_stop((uv_loop_t *)wctx->uv_loop);
}

void wt_wake_cb(uv_async_t *ev) {
    // We just wake up the uv loop here if it is blocked waiting for IO, real
    // work is run later when wt_work_cb is called as part of the "check" phase.
}

// When a worker takes an actor from a ready queue, it keeps running the
// actor's continuations while the actor has work and one of these holds: it
// has run fewer than KEEP_CONTS of them and less than KEEP_NS has passed
// since it took the actor, or no other actor waits for the worker and it is
// not due to look at the injection queue first and at another worker's queue
// (look_due). Then the actor goes to the end of its queue.
#define KEEP_CONTS 8
#define KEEP_NS (10 * 1000)

// The worker loop reads the time before and after each continuation, so a
// read must be cheap. Where we can, we read the CPU's own counter instead of
// calling uv_clock_gettime(): CNTVCT_EL0 on aarch64, and the TSC on x86_64
// when the CPU says that it ticks at a constant rate. Both are timers, not
// cycle counters. They tick at a fixed rate whatever the frequency of the
// core, and all cores of a chip, performance and efficiency cores alike, read
// the same count, so the time does not jump when a worker moves to another
// core. On a machine with several x86 sockets whose TSCs are not in step,
// times read on two sockets differ by the offset between their TSCs: a
// worker that moves to another socket sees the time jump, and a ready stamp
// taken on one socket and compared on another is off (stamp_us). This
// affects only the statistics, and around a move the decisions to keep
// running an actor. counter_mult converts counter ticks to nanoseconds: ns =
// ticks * counter_mult / 2^32. It is 0 when there is no such counter.
// counter_name is the clock we read, for --rts-verbose.
static uint64_t counter_mult = 0;
static const char *counter_name = "uv_clock_gettime()";

#if defined(__aarch64__) || defined(__x86_64__)
static inline uint64_t read_counter(void) {
#if defined(__aarch64__)
    uint64_t ticks;
    __asm__ volatile("mrs %0, cntvct_el0" : "=r"(ticks) :: "memory");
    return ticks;
#else
    return __builtin_ia32_rdtsc();
#endif
}
#endif

static inline int64_t now_ns(void) {
#if defined(__aarch64__) || defined(__x86_64__)
    if (counter_mult)
        return ((unsigned __int128)read_counter() * counter_mult) >> 32;
#endif
    uv_timespec64_t ts;
    uv_clock_gettime(UV_CLOCK_MONOTONIC, &ts);
    return ts.tv_sec * 1000000000 + ts.tv_nsec;
}

// Sets counter_mult. Called once, before the workers start.
static void init_counter(void) {
#if defined(__aarch64__)
    uint64_t freq;
    __asm__ volatile("mrs %0, cntfrq_el0" : "=r"(freq));
    if (freq > 0) {
        counter_mult = ((uint64_t)1000000000 << 32) / freq;
        counter_name = "CNTVCT_EL0";
    }
#elif defined(__x86_64__)
    // CPUID leaf 0x80000007, EDX bit 8: the TSC is invariant, it ticks at a
    // constant rate through frequency changes and idle states. Without it,
    // the rate follows the core clock and we keep calling uv_clock_gettime().
    // The rate is not known up front, so we measure it against
    // CLOCK_MONOTONIC over 1 ms.
    unsigned int eax, ebx, ecx, edx;
    if (!__get_cpuid(0x80000007, &eax, &ebx, &ecx, &edx) || !(edx & (1 << 8)))
        return;
    int64_t ns0 = now_ns(), ns1;
    uint64_t ticks0 = read_counter();
    while ((ns1 = now_ns()) - ns0 < 1000 * 1000)
        ;
    counter_mult = ((unsigned __int128)(ns1 - ns0) << 32) / (read_counter() - ticks0);
    counter_name = "TSC";
#endif
}

// Whether workers record how long the actors they take from ready queues
// waited (note_wait). Only the RTS mon output shows these statistics, so
// this is set when the mon output is on: a mon log, a mon socket or the
// dump at exit. main() sets it before the workers start.
bool record_waits = false;

// The worker with statistics s took an actor whose ready stamp was d
// nanoseconds before the start of its continuation. A negative d counts
// as 0.
static inline void note_wait(struct wt_stat *s, int64_t d) {
    if (d < 0)
        d = 0;
    WT_STAT_ADD(s->wait_count, 1);
    WT_STAT_ADD(s->wait_sum, d);
    if ((uint64_t)d > s->wait_max)
        WT_STAT_SET(s->wait_max, d);
    if      (d < 1   * 1000)       { WT_STAT_ADD(s->wait_1us, 1); }
    else if (d < 10  * 1000)       { WT_STAT_ADD(s->wait_10us, 1); }
    else if (d < 100 * 1000)       { WT_STAT_ADD(s->wait_100us, 1); }
    else if (d < 1   * 1000000)    { WT_STAT_ADD(s->wait_1ms, 1); }
    else if (d < 10  * 1000000)    { WT_STAT_ADD(s->wait_10ms, 1); }
    else if (d < 100 * 1000000)    { WT_STAT_ADD(s->wait_100ms, 1); }
    else if (d < 1   * 1000000000) { WT_STAT_ADD(s->wait_1s, 1); }
    else                           { WT_STAT_ADD(s->wait_inf, 1); }
}

// Whether another actor waits for this worker: pinned to it or in its local
// queue. The injection queue is left out: the worker takes from it only when
// it is due to look (look_due) or has nothing else.
static inline bool others_waiting(int64_t wtid) {
    return !rq_empty(&rqs[wtid]) || !rq_empty(&lrqs[wtid]);
}

#ifdef ACTON_THREADS
// Waking workers. A worker other than the main thread that finds no work
// parks: it announces this in wt_park and then sleeps in its libuv loop until
// uv_async_send wakes it. Work that another worker should take is injected
// work and any actor in a local queue: the owner of that queue runs one
// continuation at a time, so while it runs one, its actors wait for as long as
// that takes. For such work one parked worker is woken, unless a thread
// already holds the searching role: the worker that holds it, or that gets it
// from the waker that holds it, finds the work, and a searcher that finds work
// wakes the next one if more work is visible, so a burst spreads out one
// worker at a time.
//
// A worker woken by wake_searcher has the searching role: it searches until it
// takes an actor (found_work) or parks, and park gives the role back to it if
// work appeared and no other thread holds the role. Only one thread holds the
// searching role at a time: wake_ctl.searching is 1 while a waker or a worker
// holds it, and only the holder sets it back to 0. A waker sets searching from
// 0 to 1 and hands the role to the worker it claims, or sets it back to 0 if
// it finds none to claim, and then tries again while work is visible and a
// worker reads as parked. A waker claims a parked worker by moving its wt_park
// state from WT_PARKED to WT_CLAIMED, so that only this waker wakes it.
//
// A parking worker stores WT_PARKED in wt_park and increments parked, fences
// (seq_cst), and then looks once more at its pinned queue and at the work that
// other workers should take (surplus_visible), which includes its own local
// queue. A worker that makes such work visible fences (seq_cst) after the
// stores that do so and before it reads parked and searching: wake_searcher
// fences on entry. So either the waker sees the parked worker and wakes it, or
// the parking worker sees the work, or the waker reads searching as 1 and
// leaves the work to the searching role. The thread that next sets searching
// to 0 fences after it, in park, found_work or wake_searcher, and then sees
// the work.
//
// wake_wt calls wake_searcher after an actor went to the injection queue. A
// worker adds actors to its own local queue without waking another worker:
// when it makes an actor ready (ENQ_ready) and when it moves actors there from
// another queue (deq_injected, lrq_balance, lrq_steal). It does so only between
// continuations: it moves actors in DEQ_ready, right before it starts a
// continuation, and it makes actors ready while it handles a continuation's
// result, since the messages that a continuation sends wait in $outgoing until
// then, and in libuv callbacks on its loop, which run outside its work
// callback. When it starts its next continuation and its local queue holds
// actors, it calls wake_searcher (offer_local), whose fence comes after every
// store that put those actors there. Until then, a worker that parks can miss
// them, and so can a thread that gives up the searching role, in found_work,
// park or wake_searcher, but only when that thread's fence comes before the
// owner's, and then the owner reads what that thread stored in parked and
// searching. If the queue is empty, the owner neither fences nor reads parked
// and searching, so a worker that runs one actor at a time with no actor
// waiting behind it, as in a ring of actors that pass one message around,
// wakes no other worker. A worker without work still sees the next actor of
// the ring as work and can steal it before its owner does, and a searcher that
// takes an actor can wake a parked worker for it (found_work). After a result,
// the next continuation starts right away, unless the worker yields to its
// loop after 20 ms. Then it starts after the libuv callbacks of one loop
// iteration. A libuv callback delivers messages with $ASYNC, which calls
// wake_wt with the queue that ENQ_ready returned: for an actor that went to
// the worker's own local queue, the worker's own id, so this wakes only its
// own loop. After timer and I/O callbacks, the work callback runs later in the
// same loop iteration, and after close callbacks, this wake makes it run in
// the next one without waiting for another event.
enum { WT_AWAKE = 0, WT_PARKED = 1, WT_CLAIMED = 2 };

static struct {
    _Atomic int32_t state;
} __attribute__((aligned(128))) wt_park[MAX_WTHREADS];

static struct {
    _Atomic int32_t parked;     // workers in WT_PARKED
    _Atomic int32_t searching;  // 1 while a thread holds the searching role
    _Atomic uint32_t next;      // where the next scan for parked workers starts
} __attribute__((aligned(128))) wake_ctl;

// Whether there is work for a worker other than its owner: injected, or in
// a local queue that holds actors
static bool surplus_visible(void) {
    if (!rq_empty(&rqs[SHARED_RQ]))
        return true;
    for (int64_t v = 1; v <= num_wthreads; v++) {
        if (!rq_empty(&lrqs[v]))
            return true;
    }
    return false;
}

// Whether a worker reads as parked (WT_PARKED in wt_park)
static bool parked_visible(void) {
    for (int64_t i = 1; i <= num_wthreads; i++) {
        if (atomic_load_explicit(&wt_park[i].state, memory_order_relaxed) == WT_PARKED)
            return true;
    }
    return false;
}

// Wake a parked worker to search, unless none is parked or a thread already
// holds the searching role. The caller is not parked: it is a worker in
// WT_AWAKE or a thread that is not a worker, so it never claims itself.
static void wake_searcher(void) {
    atomic_thread_fence(memory_order_seq_cst);
    while (atomic_load(&wake_ctl.searching) == 0 && atomic_load(&wake_ctl.parked) != 0) {
        int32_t zero = 0;
        if (!atomic_compare_exchange_strong(&wake_ctl.searching, &zero, 1))
            return;
        int64_t n = num_wthreads;
        uint32_t start = atomic_fetch_add(&wake_ctl.next, 1);
        for (int64_t k = 0; k < n; k++) {
            int64_t i = 1 + (int64_t)((start + k) % n);
            int32_t parked = WT_PARKED;
            if (atomic_load_explicit(&wt_park[i].state, memory_order_relaxed) == WT_PARKED
                && atomic_compare_exchange_strong(&wt_park[i].state, &parked, WT_CLAIMED)) {
                atomic_fetch_sub(&wake_ctl.parked, 1);
                uv_async_send(&wake_ev[i]);
                return;
            }
        }
        // No parked worker to claim after all. Give the searching role back.
        // A waker that read searching as 1 while we held it left its work to
        // us, and a worker that parked before that work was visible sleeps
        // without it. After our fence such a worker reads as parked, so we
        // try again while work is visible and a worker reads as parked. A
        // worker counted in parked that no longer reads as parked is awake,
        // or claimed by a waker, which wakes it and hands it the searching
        // role.
        atomic_store(&wake_ctl.searching, 0);
        atomic_thread_fence(memory_order_seq_cst);
        if (!surplus_visible() || !parked_visible())
            return;
    }
}

// Worker w starts a continuation. The actors in its local queue wait for as
// long as that takes, so if the queue holds actors, we call wake_searcher,
// which wakes a searcher if a worker is parked and no thread holds the
// searching role. It fences (seq_cst) before it reads parked and searching,
// and the fence pairs with the one in park. Only we add to our queue, so every
// store that put the actors there comes before our fence. A worker that parks
// increments parked, fences and then looks at every local queue
// (surplus_visible): if its fence comes after ours, it sees the actors unless
// a worker took them since, and if its fence comes before ours, we read it
// counted in parked. If the queue is empty, we neither fence nor read parked
// and searching.
static inline void offer_local(int64_t w) {
    if (!rq_empty(&lrqs[w]))
        wake_searcher();
}

// Mark worker w awake, when it enters its work callback or when park finds
// work. Return whether a waker claimed it, which gives it the searching role.
static bool unpark(int64_t w) {
    int32_t st = atomic_exchange(&wt_park[w].state, WT_AWAKE);
    if (st != WT_AWAKE)
        WT_STAT_SET(wt_stats[w].state, WT_Idle);
    if (st == WT_CLAIMED)
        return true;
    if (st == WT_PARKED)
        atomic_fetch_sub(&wake_ctl.parked, 1);
    return false;
}

// The searching worker found work. It gives up the searching role and, if
// more work is visible, wakes another worker. The fence pairs with the one
// in wake_searcher, after which a waker that read searching as 1 left its
// work to us.
static void found_work(void) {
    atomic_store(&wake_ctl.searching, 0);
    atomic_thread_fence(memory_order_seq_cst);
    if (surplus_visible())
        wake_searcher();
}

// Worker w found no work. Announce that it parks, then look once more at
// every queue it takes from and at the surplus that enqueuers wake for.
// Return true if it may sleep, or false if work appeared. *searching says
// whether w holds the searching role, before and after.
static bool park(int64_t w, volatile bool *searching) {
    bool was_searching = *searching;
    if (was_searching) {
        *searching = false;
        atomic_store(&wake_ctl.searching, 0);
    }
    atomic_store(&wt_park[w].state, WT_PARKED);
    atomic_fetch_add(&wake_ctl.parked, 1);
    atomic_thread_fence(memory_order_seq_cst);
    if (rq_empty(&rqs[w]) && !surplus_visible()) {
        WT_STAT_SET(wt_stats[w].state, WT_Sleeping);
        WT_STAT_ADD(wt_stats[w].sleeps, 1);
        return true;
    }
    // Work appeared. A waker that claimed us meanwhile gave us the searching
    // role. Otherwise, if we were the searcher, take the role back unless
    // another thread holds it: wakers that read searching as 1 left their work
    // to the holder, and found_work wakes the next worker for the rest.
    if (unpark(w)) {
        *searching = true;
    } else if (was_searching) {
        int32_t zero = 0;
        *searching = atomic_compare_exchange_strong(&wake_ctl.searching, &zero, 1);
    }
    return false;
}
#endif

void wt_work_cb(uv_check_t *ev) {
    WorkerCtx wctx = (WorkerCtx)ev->data;
    assert(wctx->id >= 0 && wctx->id < MAX_WTHREADS);
    // This worker's entry in wt_stats. It is set before any setjmp and
    // never changes, so it keeps its value without volatile.
    struct wt_stat *ws = &wt_stats[wctx->id];
    // current: the actor this worker runs. It stays set from one iteration
    // to the next while the worker keeps running the same actor.
    // taken_ns: when the worker took that actor from a queue
    // conts: how many of its continuations the worker has run since
    volatile B_Actor current = NULL;
    volatile int64_t taken_ns = 0;
    volatile int conts = 0;
#ifdef ACTON_THREADS
    volatile bool searching = false;
    if (wctx->id > 0)
        searching = unpark(wctx->id);
#endif

    // We read the time before and after each continuation. The time between
    // continuations, and from the start of this call to the first one, is
    // bookkeeping. Like the variables above, these are volatile so that they
    // keep their values when a continuation raises and we longjmp back to the
    // setjmp of jump0 (see struct WorkerCtx). end_ns is also when this worker
    // last finished a continuation, or start_ns if it has finished none in
    // this call.
    volatile int64_t start_ns = now_ns();
    volatile int64_t end_ns = start_ns;
    while (true) {
        maybe_sync_pause();
        if (rts_exit) {
            return;
        }
        bool continued = current != NULL;
        if (!continued) {
            current = DEQ_ready(wctx, end_ns);
            if (!current) {
#ifdef ACTON_THREADS
                if (wctx->id > 0) {
                    if (park(wctx->id, &searching))
                        return;
                    continue;
                }
#endif
                // Actors pinned to this thread come with a wake of their
                // own. A full fence before looking once more means that
                // either the enqueuer's wake reaches us or we see its actor.
                atomic_thread_fence(memory_order_seq_cst);
                current = DEQ_ready(wctx, end_ns);
                if (!current)
                    return;
            }
#ifdef ACTON_THREADS
            if (searching) {
                searching = false;
                found_work();
            }
#endif
            WT_STAT_SET(ws->state, WT_Working);
        }
        SET_SELF(current);
        // m is volatile like the variables above. Its stores go through
        // ACTON_STORE, which reads m once for the store and the barrier.
        volatile B_Msg m = current->B_Msg;
        $Cont cont = m->$cont;
        $WORD val = m->value;

#ifdef ACTON_THREADS
        if (wctx->id > 0)
            offer_local(wctx->id);
#endif
        int64_t cont_start_ns = now_ns();
        if (!continued) {
            taken_ns = cont_start_ns;
            conts = 0;
            if (record_waits)
                note_wait(ws, (int64_t)stamp_diff(stamp_us(cont_start_ns), m->$ready_us) * 1000);
        }
        {
            int64_t diff = cont_start_ns - end_ns;
            WT_STAT_ADD(ws->bkeep_count, 1);
            WT_STAT_ADD(ws->bkeep_sum, diff);
            if      (diff < 100)              { WT_STAT_ADD(ws->bkeep_100ns, 1); }
            else if (diff < 1   * 1000)       { WT_STAT_ADD(ws->bkeep_1us, 1); }
            else if (diff < 10  * 1000)       { WT_STAT_ADD(ws->bkeep_10us, 1); }
            else if (diff < 100 * 1000)       { WT_STAT_ADD(ws->bkeep_100us, 1); }
            else if (diff < 1   * 1000000)    { WT_STAT_ADD(ws->bkeep_1ms, 1); }
            else if (diff < 10  * 1000000)    { WT_STAT_ADD(ws->bkeep_10ms, 1); }
            else if (diff < 100 * 1000000)    { WT_STAT_ADD(ws->bkeep_100ms, 1); }
            else if (diff < 1   * 1000000000) { WT_STAT_ADD(ws->bkeep_1s, 1); }
            else if (diff < (int64_t)10  * 1000000000) { WT_STAT_ADD(ws->bkeep_10s, 1); }
            else if (diff < (int64_t)100 * 1000000000) { WT_STAT_ADD(ws->bkeep_100s, 1); }
            else                              { WT_STAT_ADD(ws->bkeep_inf, 1); }
        }

        $R r;
        // The first continuation in each call pushes jump0, which then stays
        // at the bottom of the frame stack until the loop polls again.
        if (wctx->jump_top == &wctx->jump0 || $PUSH(&wctx->jump0)) {   // Normal path
            rtsd_printf("## Running actor %" PRId64 " : %s", current->$globkey, current->$class->$name);
            r = cont->$class->__call__(cont, val);
            assert(wctx->jump_top == &wctx->jump0);     // the continuation popped every try it pushed

            end_ns = now_ns();
            int64_t diff = end_ns - cont_start_ns;

            WT_STAT_ADD(ws->conts_count, 1);
            WT_STAT_ADD(ws->conts_sum, diff);

            if      (diff < 100)              { WT_STAT_ADD(ws->conts_100ns, 1); }
            else if (diff < 1   * 1000)       { WT_STAT_ADD(ws->conts_1us, 1); }
            else if (diff < 10  * 1000)       { WT_STAT_ADD(ws->conts_10us, 1); }
            else if (diff < 100 * 1000)       { WT_STAT_ADD(ws->conts_100us, 1); }
            else if (diff < 1   * 1000000)    { WT_STAT_ADD(ws->conts_1ms, 1); }
            else if (diff < 10  * 1000000)    { WT_STAT_ADD(ws->conts_10ms, 1); }
            else if (diff < 100 * 1000000)    { WT_STAT_ADD(ws->conts_100ms, 1); }
            else if (diff < 1   * 1000000000) { WT_STAT_ADD(ws->conts_1s, 1); }
            else if (diff < (int64_t)10  * 1000000000) { WT_STAT_ADD(ws->conts_10s, 1); }
            else if (diff < (int64_t)100 * 1000000000) { WT_STAT_ADD(ws->conts_100s, 1); }
            else                              { WT_STAT_ADD(ws->conts_inf, 1); }
        } else {                                                       // Exceptional path
            end_ns = now_ns();
            assert(wctx->jump_top == &wctx->jump0);
            assert(wctx->jump0.xval != NULL);
            B_BaseException ex = wctx->jump0.xval;
            rtsd_printf("## (%" PRId64 ") Actor %" PRId64 " : %s longjmp exception: %s", wctx->id, current->$globkey, current->$class->$name, ex->$class->$name);
            r = $R_FAIL(ex);
        }
        // The continuation has returned, and this worker runs no actor code
        // until the next continuation. Allocations from here on can run
        // finalizers, and the __cleanup__ that a finalizer calls sends a
        // message. With current as self, the message would join the outgoing
        // queue of current after this iteration has sent the queued messages,
        // and stay there until current finishes another message, which may
        // never happen. With no self, the message is sent at once.
        SET_SELF(NULL);
        // Every actor that this iteration makes ready gets the end of the
        // continuation as its ready stamp.
        uint32_t end_us = stamp_us(end_ns);

        bool more = false;             // the actor still has work
        switch (r.tag) {
        case $RDONE: {
            save_actor_state(current, m, end_us);
            ACTON_STORE(m, m->value, r.value);              // m->value holds the message result,
            B_Actor b = FREEZE_waiting(m, MARK_RESULT);      // so mark this and stop further m->waiting additions
            while (b) {
                B_Msg bm = b->B_Msg;
                bm->value = r.value;
                ACTON_WBAR(bm, &bm->value, r.value);
                b->$waitsfor = NULL;
                B_Actor c = b->$next;
                ENQ_ready(b, end_us);
                rtsd_printf("## Waking up actor %" PRId64 " : %s", b->$globkey, b->$class->$name);
                b = c;
            }
            rtsd_printf("## DONE actor %" PRId64 " : %s", current->$globkey, current->$class->$name);
            if (DEQ_msg(current)) {
                more = true;
            }
            break;
        }
        case $RCONT: {
            ACTON_STORE(m, m->$cont, r.cont);
            ACTON_STORE(m, m->value, r.value);
            rtsd_printf("## CONT actor %" PRId64 " : %s", current->$globkey, current->$class->$name);
            more = true;
            break;
        }
        case $RFAIL: {
            $Catcher c = current->$catcher;
            if (c) {                            // Normal exception handling
                c->xval = (B_BaseException)r.value;
                ACTON_WBAR(c, &c->xval, r.value);
                $Cont k = c->$cont;
                ACTON_STORE(m, m->$cont, k);
                m->value = B_False;             // False signals the exceptional branch
                rtsd_printf("## FAIL/handle actor %" PRId64 " : %s", current->$globkey, current->$class->$name);
                more = true;
            } else {                            // An unhandled exception
                save_actor_state(current, m, end_us);
                B_BaseException ex = (B_BaseException)r.value;
                ACTON_STORE(m, m->value, r.value);                  // m->value holds the raised exception,
                B_Actor b = FREEZE_waiting(m, MARK_EXCEPTION);       // so mark this and stop further m->waiting additions
                // If any other actor is waiting for our result / exception,
                // then we consider the exception handled and we can avoid
                // printing the exception both in the originating actor and in
                // the waiting actor. Thus we only print Unhandled exception in
                // the originating actor when there is no one waiting for us.
                if (!b)
                    print_unhandled_exception(ex, "Unhandled exception in actor: %s[%" PRId64 "]:\n  ", unmangle_name(current->$class->$name), current->$globkey);
                while (b) {
                    B_Msg bm = b->B_Msg;
                    bm->$cont = &$Fail$instance;
                    bm->value = r.value;
                    ACTON_WBAR(bm, &bm->value, r.value);
                    b->$waitsfor = NULL;
                    B_Actor c = b->$next;
                    ENQ_ready(b, end_us);
                    rtsd_printf("## Propagating exception to actor %" PRId64 " : %s", b->$globkey, b->$class->$name);
                    b = c;
                }
                if (DEQ_msg(current)) {
                    more = true;
                }
                rtsd_printf("## Done handling failed actor %" PRId64 " : %s", current->$globkey, current->$class->$name);
            }
            break;
        }
        case $RWAIT: {
#ifdef ACTON_DB
            if (db) {
                int success = 0, ret = 0, minority_status = 0;
                reverse_outgoing_queue(current);
                while(!success && !rts_exit) {
                    uuid_t * txnid = remote_new_txn(db);
                    if(txnid == NULL)
                        continue;
                    serialize_actor(current, txnid);
                    serialize_newborns(current, txnid);
                    FLUSH_outgoing_db(current, current->B_Msg->$baseline, txnid);
                    serialize_msg(current->B_Msg, txnid);
                    ret = remote_commit_txn(txnid, &minority_status, db);
                    rtsd_printf("############## Commit returned %d, minority_status %d", ret, minority_status);
                    if(handle_status_and_schema_mismatch(ret, minority_status, current->$globkey))
                        continue;
                    if(ret == VAL_STATUS_COMMIT)
                        success = 1;
                }
                if (success)
                    ACTON_STORE(current, current->$newborns, NULL);
            } else {
#endif
                reverse_outgoing_queue(current);
#ifdef ACTON_DB
            }
#endif
            ACTON_STORE(m, m->$cont, r.cont);
            B_Msg x = (B_Msg)r.value;
            assert(x != NULL);

            // Send the actor's messages before it waits: once it is on x's
            // waiting list, x's completion can enqueue it and another worker
            // can run it, while flushing still reads its current message. If
            // x completes first, ADD_waiting sees that and the actor goes on.
            FLUSH_outgoing_local(current, current->B_Msg->$baseline, end_us);
            bool added_waiting = ADD_waiting(current, x);

            if (added_waiting) {      // x->cont is a proper $Cont: x is still being processed so current was added to x->waiting
                rtsd_printf("## AWAIT actor %" PRId64 " : %s", current->$globkey, current->$class->$name);
            } else if (EXCEPTIONAL(x)) {        // x->cont == MARK_EXCEPTION: x->value holds the raised exception, current is not in x->waiting
                rtsd_printf("## AWAIT/fail actor %" PRId64 " : %s", current->$globkey, current->$class->$name);
                m->$cont = &$Fail$instance;
                $WORD v = x->value;
                ACTON_STORE(m, m->value, v);
                more = true;
            } else {                            // x->cont == MARK_RESULT: x->value holds the final response, current is not in x->waiting
                rtsd_printf("## AWAIT/wakeup actor %" PRId64 " : %s", current->$globkey, current->$class->$name);
                $WORD v = x->value;
                ACTON_STORE(m, m->value, v);
                more = true;
            }
            break;
        }
        }
        // If the actor still has work, run it again here instead of putting
        // it back on the queue. Putting it back would cost a push and a pop,
        // make the actor wait behind every actor in our queue, and could move
        // it to another core. It runs again while one of the conditions at
        // KEEP_CONTS holds. An actor that was pinned to another worker
        // during this continuation, for example by set_actor_affinity, goes
        // to that worker's queue instead.
        bool keep = false;
        if (more) {
            conts++;
            bool runs_here = current->$affinity == SHARED_RQ
                             || current->$affinity == wctx->id;
            keep = runs_here
                   && ((!others_waiting(wctx->id) && !look_due(wctx, end_ns))
                       || (conts < KEEP_CONTS && end_ns - taken_ns < KEEP_NS));
            if (!keep)
                ENQ_ready(current, end_us);
        }
        if (!keep)
            current = NULL;

        // The state is for statistics only: working while we hold an actor
        if (!current)
            WT_STAT_SET(ws->state, WT_Idle);

        // run for max 20ms before yielding to IO
        // NOTE: since we are not preemptive, a single long continuation can
        // exceed this cap
        if (end_ns - start_ns > 20*1000000) {
            if (current) {
                ENQ_ready(current, end_us);
                WT_STAT_SET(ws->state, WT_Idle);
            }
            break;
        }
    }

    // if there's more work, wake up ourselves again to process more but
    // interleave with some IO
    uv_async_send(&wake_ev[wctx->id]);
}

// A worker with nothing to run waits in libuv's poll, whose stack frame holds
// an array of 1024 events: 32 KiB with kqueue, 12 to 16 KiB with epoll. The
// kernel fills in only the events it returns, and the rest of the array keeps
// what earlier calls left at that depth of the stack, such as pointers to the
// actors, messages and continuations that the worker ran last, or to an
// exception that a continuation raised. The collector scans the stack of a
// waiting thread from its stack pointer up, so these pointers keep their
// objects alive for as long as the worker waits, and an actor with a
// __cleanup__ that they reach is not finalized. Just before the loop polls,
// clear_before_poll zeroes 64 KiB of stack in its own frame, which the poll's
// frame then reuses.
//
// The collector also scans the worker context. There, jump0, the worker
// loop's exception frame, holds the registers that its setjmp saved, and in
// an optimized build these can include the continuation that the worker was
// about to run and its argument. So clear_before_poll also drops jump0 and
// zeroes it, and the first continuation after the poll pushes it again.
//
// The collector also scans the registers of a waiting thread. On Linux it
// stops the thread with a signal, and the kernel saves the thread's registers,
// the vector registers included, in the signal frame on its stack, which the
// collector scans with the rest of the stack. A caller-saved register keeps
// what the worker's code last put in it until other code overwrites it, and
// the code on the way into the poll overwrites only some of them. In an
// optimized build one of them can point into a message that the worker
// handled, which keeps the message and its actor alive. Vector registers hold
// pointers too, since compiled code copies objects through them. So
// clear_before_poll zeroes all the caller-saved registers when it returns,
// the vector registers included.
#define POLL_STACK_CLEAR (64 * 1024)

__attribute__((zero_call_used_regs("all")))
static void clear_before_poll(uv_prepare_t *ev) {
    WorkerCtx wctx = GET_WCTX();
    assert(wctx->jump_top == NULL || wctx->jump_top == &wctx->jump0);   // no try is open
    wctx->jump_top = NULL;
    memset(&wctx->jump0, 0, sizeof(wctx->jump0));

    char area[POLL_STACK_CLEAR];
    memset(area, 0, sizeof(area));
    // Nothing reads the area, so tell the compiler that something might
    __asm__ __volatile__("" : : "r"(area) : "memory");
}

// SET_SELF stores the current actor into the worker context for every
// continuation, without a write barrier.
static WorkerCtx new_worker_ctx(void) {
    return acton_gc_malloc_rescanned_aligned(_Alignof(struct WorkerCtx), sizeof(struct WorkerCtx));
}

static uint64_t current_stack_size(void) {
#if defined(__APPLE__)
    return pthread_get_stacksize_np(pthread_self());
#elif defined(__linux__)
    pthread_attr_t attr;
    if (pthread_getattr_np(pthread_self(), &attr) != 0)
        return 0;
    size_t size = 0;
    int err = pthread_attr_getstacksize(&attr, &size);
    pthread_attr_destroy(&attr);
    // With glibc the attributes hold the address where the mapping of the
    // stack ends, and a section of the heap can start there. When this
    // function is inlined into main_loop, the collector scans them for as
    // long as the worker runs, and the first object of that section would
    // never be freed.
    explicit_bzero(&attr, sizeof(attr));
    return err ? 0 : (uint64_t)size;
#else
    return 0;
#endif
}

void *main_loop(void *idx) {
    WorkerCtx wctx = new_worker_ctx();
    wctxs[(intptr_t)idx] = wctx;
    wctx->id = (intptr_t)idx;
    wctx->uv_loop = uv_loops[wctx->id];
    wctx->jump_top = NULL;
    wctx->actor = NULL;
    wctx->construction = NULL;
    start_worker_keys(wctx);
    wctx->inject_due = 0;
    wctx->steal_seed = 2654435761u * (uint32_t)(wctx->id + 1);
    wctx->balance_next = 0;
#ifdef ACTON_THREADS
    thread_wctx = wctx;
#endif

    char tname[11]; // Enough for "Worker XXX\0"
    snprintf(tname, sizeof(tname), "Worker %" PRId64, wctx->id);
#ifdef ACTON_THREADS
#if defined(IS_MACOS)
    pthread_setname_np(tname);
#else
    pthread_setname_np(pthread_self(), tname);
#endif
#endif

    uv_check_init(wctx->uv_loop, &work_ev[wctx->id]);
    work_ev[wctx->id].data = wctx;
    uv_check_start(&work_ev[wctx->id], (uv_check_cb)wt_work_cb);

    WT_STAT_SET(wt_stats[wctx->id].state, WT_Idle);
    WT_STAT_SET(wt_stats[wctx->id].stack_size, current_stack_size());
    int r = uv_run(wctx->uv_loop, UV_RUN_DEFAULT);
    WT_STAT_SET(wt_stats[wctx->id].state, WT_NoExist);
    rtsd_printf("Exiting...");
    return NULL;
}

////////////////////////////////////////////////////////////////////////////////////////

void $register_rts () {
  // The class structs that the RTS defines in C, before the first object of
  // one of them is allocated from the collector. The module initialization of
  // __builtin__ describes those of messages and actors.
  ACTON_GC_DESCRIBE(&ConstructionContextG_methods, struct ConstructionContext,
                    ConstructionContextG_GCFIELDS);
  ACTON_GC_DESCRIBE(&$CatcherG_methods, struct $Catcher, $CatcherG_GCFIELDS);
  ACTON_GC_DESCRIBE(&$ConstContG_methods, struct $ConstCont, $ConstContG_GCFIELDS);
  ACTON_GC_DESCRIBE(&$DoneG_methods, struct $Cont, $ContG_GCFIELDS);
  ACTON_GC_DESCRIBE(&$FailG_methods, struct $Cont, $ContG_GCFIELDS);
  $register_force(MSG_ID,&B_MsgG_methods);
  $register_force(ACTOR_ID,&B_ActorG_methods);
  $register_force(CATCHER_ID,&$CatcherG_methods);
  $register_force(PROC_ID,&$procG_methods);
  $register_force(ACTION_ID,&$actionG_methods);
  $register_force(MUT_ID,&$mutG_methods);
  $register_force(PURE_ID,&$pureG_methods);
  $register_force(CONT_ID,&$ContG_methods);
  $register_force(DONE_ID,&$DoneG_methods);
  $register_force(CONSTCONT_ID,&$ConstContG_methods);
  $register(&$DoneG_methods);
  $register(&B_EnvG_methods);
  // $Fail$instance ends up in message $cont slots when an exception propagates
  // to a waiting actor ($RFAIL wake, and the await-on-failed-message path). It
  // must be registered like $Done, or serializing such a message emits no
  // header row for the $cont field and the blob misaligns on recovery.
  $register(&$FailG_methods);
}
 
////////////////////////////////////////////////////////////////////////////////////////

#ifdef ACTON_DB
void dbc_ops_stats_to_json(yyjson_mut_doc *doc, yyjson_mut_val *j_mpoint, struct dbc_ops_stat *ops_stat) {
    yyjson_mut_val *j_ops_stat = yyjson_mut_obj(doc);
    yyjson_mut_obj_add_val(doc, j_mpoint, ops_stat->name, j_ops_stat);

    yyjson_mut_obj_add_int(doc, j_ops_stat, "called",     ops_stat->called);
    yyjson_mut_obj_add_int(doc, j_ops_stat, "completed",  ops_stat->completed);
    yyjson_mut_obj_add_int(doc, j_ops_stat, "success",    ops_stat->success);
    yyjson_mut_obj_add_int(doc, j_ops_stat, "error",      ops_stat->error);
    yyjson_mut_obj_add_int(doc, j_ops_stat, "no_quorum",  ops_stat->no_quorum);
    yyjson_mut_obj_add_int(doc, j_ops_stat, "time_sum",   ops_stat->time_sum);
    yyjson_mut_obj_add_int(doc, j_ops_stat, "time_100ns", ops_stat->time_100ns);
    yyjson_mut_obj_add_int(doc, j_ops_stat, "time_1us",   ops_stat->time_1us);
    yyjson_mut_obj_add_int(doc, j_ops_stat, "time_10us",  ops_stat->time_10us);
    yyjson_mut_obj_add_int(doc, j_ops_stat, "time_100us", ops_stat->time_100us);
    yyjson_mut_obj_add_int(doc, j_ops_stat, "time_1ms",   ops_stat->time_1ms);
    yyjson_mut_obj_add_int(doc, j_ops_stat, "time_10ms",  ops_stat->time_10ms);
    yyjson_mut_obj_add_int(doc, j_ops_stat, "time_100ms", ops_stat->time_100ms);
    yyjson_mut_obj_add_int(doc, j_ops_stat, "time_1s",    ops_stat->time_1s);
    yyjson_mut_obj_add_int(doc, j_ops_stat, "time_10s",   ops_stat->time_10s);
    yyjson_mut_obj_add_int(doc, j_ops_stat, "time_100s",  ops_stat->time_100s);
    yyjson_mut_obj_add_int(doc, j_ops_stat, "time_inf",   ops_stat->time_inf);

}
#endif


const char* stats_to_json () {
    yyjson_mut_doc *doc = yyjson_mut_doc_new(NULL);
    yyjson_mut_val *root = yyjson_mut_obj(doc);
    yyjson_mut_doc_set_root(doc, root);

    yyjson_mut_obj_add_str(doc, root, "name", appname);

    yyjson_mut_obj_add_int(doc, root, "pid", pid);

    uv_timespec64_t ts;
    if (uv_clock_gettime(UV_CLOCK_REALTIME, &ts) != 0) {
        log_fatal("Unable to get precise time");
        return NULL;
    }
    struct tm tm;
#ifdef _WIN32
    errno_t result = localtime_s(&tm, &ts.tv_sec);
    if (result != 0) {
        char errmsg[1024] = "Error getting time: ";
        uv_strerror_r(errno, errmsg + strlen(errmsg), sizeof(errmsg) - strlen(errmsg));
        log_warn("%s", errmsg);
        return NULL;
    }
#else
    time_t seconds = (time_t)ts.tv_sec;
    localtime_r(&seconds, &tm);
#endif
    char dt[32];    // = "YYYY-MM-ddTHH:mm:ss.SSS+0000";
    strftime(dt, 32, "%Y-%m-%dT%H:%M:%S.000%z", &tm);
    sprintf(dt + 20, "%03hu%s", (unsigned short)(ts.tv_nsec / 1000000), dt + 23);

    yyjson_mut_obj_add_str(doc, root, "datetime", dt);

    // Worker threads
    yyjson_mut_val *j_stat = yyjson_mut_obj(doc);
    yyjson_mut_obj_add_val(doc, root, "wt", j_stat);
#define WT(f) WT_STAT_GET(wt_stats[i].f)
    for (unsigned int i = 1; i < NUM_THREADS; i++) {
        uint64_t qlen = __atomic_load_n(&rqs[i].count, __ATOMIC_RELAXED)
                        + __atomic_load_n(&lrqs[i].count, __ATOMIC_RELAXED);
        yyjson_mut_val *j_wt = yyjson_mut_obj(doc);
        yyjson_mut_obj_add_val(doc, j_stat, wt_stats[i].key, j_wt);
        yyjson_mut_obj_add_str(doc, j_wt, "state",       WT_State_name[WT(state)]);
        yyjson_mut_obj_add_int(doc, j_wt, "sleeps",      WT(sleeps));
        yyjson_mut_obj_add_int(doc, j_wt, "qlen",        qlen);
        yyjson_mut_obj_add_int(doc, j_wt, "conts_count", WT(conts_count));
        yyjson_mut_obj_add_int(doc, j_wt, "conts_sum",   WT(conts_sum));
        yyjson_mut_obj_add_int(doc, j_wt, "conts_100ns", WT(conts_100ns));
        yyjson_mut_obj_add_int(doc, j_wt, "conts_1us",   WT(conts_1us));
        yyjson_mut_obj_add_int(doc, j_wt, "conts_10us",  WT(conts_10us));
        yyjson_mut_obj_add_int(doc, j_wt, "conts_100us", WT(conts_100us));
        yyjson_mut_obj_add_int(doc, j_wt, "conts_1ms",   WT(conts_1ms));
        yyjson_mut_obj_add_int(doc, j_wt, "conts_10ms",  WT(conts_10ms));
        yyjson_mut_obj_add_int(doc, j_wt, "conts_100ms", WT(conts_100ms));
        yyjson_mut_obj_add_int(doc, j_wt, "conts_1s",    WT(conts_1s));
        yyjson_mut_obj_add_int(doc, j_wt, "conts_10s",   WT(conts_10s));
        yyjson_mut_obj_add_int(doc, j_wt, "conts_100s",  WT(conts_100s));
        yyjson_mut_obj_add_int(doc, j_wt, "conts_inf",   WT(conts_inf));
        yyjson_mut_obj_add_int(doc, j_wt, "bkeep_count", WT(bkeep_count));
        yyjson_mut_obj_add_int(doc, j_wt, "bkeep_sum",   WT(bkeep_sum));
        yyjson_mut_obj_add_int(doc, j_wt, "bkeep_100ns", WT(bkeep_100ns));
        yyjson_mut_obj_add_int(doc, j_wt, "bkeep_1us",   WT(bkeep_1us));
        yyjson_mut_obj_add_int(doc, j_wt, "bkeep_10us",  WT(bkeep_10us));
        yyjson_mut_obj_add_int(doc, j_wt, "bkeep_100us", WT(bkeep_100us));
        yyjson_mut_obj_add_int(doc, j_wt, "bkeep_1ms",   WT(bkeep_1ms));
        yyjson_mut_obj_add_int(doc, j_wt, "bkeep_10ms",  WT(bkeep_10ms));
        yyjson_mut_obj_add_int(doc, j_wt, "bkeep_100ms", WT(bkeep_100ms));
        yyjson_mut_obj_add_int(doc, j_wt, "bkeep_1s",    WT(bkeep_1s));
        yyjson_mut_obj_add_int(doc, j_wt, "bkeep_10s",   WT(bkeep_10s));
        yyjson_mut_obj_add_int(doc, j_wt, "bkeep_100s",  WT(bkeep_100s));
        yyjson_mut_obj_add_int(doc, j_wt, "bkeep_inf",   WT(bkeep_inf));
        yyjson_mut_obj_add_int(doc, j_wt, "wait_count",  WT(wait_count));
        yyjson_mut_obj_add_int(doc, j_wt, "wait_sum",    WT(wait_sum));
        yyjson_mut_obj_add_int(doc, j_wt, "wait_max",    WT(wait_max));
        yyjson_mut_obj_add_int(doc, j_wt, "wait_1us",    WT(wait_1us));
        yyjson_mut_obj_add_int(doc, j_wt, "wait_10us",   WT(wait_10us));
        yyjson_mut_obj_add_int(doc, j_wt, "wait_100us",  WT(wait_100us));
        yyjson_mut_obj_add_int(doc, j_wt, "wait_1ms",    WT(wait_1ms));
        yyjson_mut_obj_add_int(doc, j_wt, "wait_10ms",   WT(wait_10ms));
        yyjson_mut_obj_add_int(doc, j_wt, "wait_100ms",  WT(wait_100ms));
        yyjson_mut_obj_add_int(doc, j_wt, "wait_1s",     WT(wait_1s));
        yyjson_mut_obj_add_int(doc, j_wt, "wait_inf",    WT(wait_inf));
        yyjson_mut_obj_add_int(doc, j_wt, "steal_ops",   WT(steal_ops));
        yyjson_mut_obj_add_int(doc, j_wt, "steal_actors", WT(steal_actors));
        yyjson_mut_obj_add_int(doc, j_wt, "balance_ops", WT(balance_ops));
        yyjson_mut_obj_add_int(doc, j_wt, "balance_actors", WT(balance_actors));
        yyjson_mut_obj_add_int(doc, j_wt, "balance_looks", WT(balance_looks));
        yyjson_mut_obj_add_int(doc, j_wt, "balance_young", WT(balance_young));
        yyjson_mut_obj_add_int(doc, j_wt, "balance_stale", WT(balance_stale));
    }
#undef WT

    // Database
    yyjson_mut_val *j_dbc = yyjson_mut_obj(doc);
    yyjson_mut_obj_add_val(doc, root, "db_client", j_dbc);

#ifdef ACTON_DB
#define X(ops_name) \
    dbc_ops_stats_to_json(doc, j_dbc, dbc_stats.ops_name);
LIST_OF_DBC_OPS
#undef X
#endif

    const char *json = yyjson_mut_write(doc, 0, NULL);
    yyjson_mut_doc_free(doc);
    return json;
}

#ifdef ACTON_DB
const char* db_membership_to_json () {
    yyjson_mut_doc *doc = yyjson_mut_doc_new(NULL);
    yyjson_mut_val *root = yyjson_mut_obj(doc);
    yyjson_mut_doc_set_root(doc, root);

    yyjson_mut_obj_add_str(doc, root, "name", appname);

    yyjson_mut_obj_add_int(doc, root, "pid", pid);

    uv_timespec64_t ts;
    if (uv_clock_gettime(UV_CLOCK_REALTIME, &ts) != 0) {
        log_fatal("Unable to get precise time");
        return NULL;
    }
    struct tm tm;
    time_t seconds = (time_t)ts.tv_sec;
    localtime_r(&seconds, &tm);
    char dt[32];    // = "YYYY-MM-ddTHH:mm:ss.SSS+0000";
    strftime(dt, 32, "%Y-%m-%dT%H:%M:%S.000%z", &tm);
    sprintf(dt + 20, "%03hu%s", (unsigned short)(ts.tv_nsec / 1000000), dt + 23);

    yyjson_mut_obj_add_str(doc, root, "datetime", dt);

    // Actual topology
    yyjson_mut_val *j_nodes = yyjson_mut_obj(doc);
    yyjson_mut_obj_add_val(doc, root, "nodes", j_nodes);
    for (snode_t * crt = HEAD(db->servers); crt!=NULL; crt = NEXT(crt)) {
        remote_server * rs = (remote_server *) crt->value;

        yyjson_mut_val *j_node = yyjson_mut_obj(doc);
        yyjson_mut_obj_add_val(doc, j_nodes, rs->id, j_node);
        yyjson_mut_obj_add_str(doc, j_node, "type", "DDB");
        yyjson_mut_obj_add_str(doc, j_node, "hostname", rs->hostname);
        yyjson_mut_obj_add_str(doc, j_node, "status", RS_status_name[rs->status]);
    }
    for (snode_t * crt = HEAD(db->rtses); crt!=NULL; crt = NEXT(crt)) {
        rts_descriptor * nd = (rts_descriptor *) crt->value;

        yyjson_mut_val *j_node = yyjson_mut_obj(doc);
        yyjson_mut_obj_add_val(doc, j_nodes, nd->id, j_node);
        yyjson_mut_obj_add_str(doc, j_node, "type", "RTS");
        yyjson_mut_obj_add_str(doc, j_node, "hostname", nd->hostname);
        yyjson_mut_obj_add_str(doc, j_node, "status", RS_status_name[nd->status]);
        yyjson_mut_obj_add_int(doc, j_node, "local_rts_id", nd->local_rts_id);
        yyjson_mut_obj_add_int(doc, j_node, "dc_id", nd->dc_id);
        yyjson_mut_obj_add_int(doc, j_node, "rack_id", nd->rack_id);
    }

    const char *json = yyjson_mut_write(doc, 0, NULL);
    yyjson_mut_doc_free(doc);
    return json;
}
#endif

const char* actors_to_json () {
    yyjson_mut_doc *doc = yyjson_mut_doc_new(NULL);
    yyjson_mut_val *root = yyjson_mut_obj(doc);
    yyjson_mut_doc_set_root(doc, root);

    yyjson_mut_obj_add_str(doc, root, "name", appname);

    yyjson_mut_obj_add_int(doc, root, "pid", pid);

    uv_timespec64_t ts;
    if (uv_clock_gettime(UV_CLOCK_REALTIME, &ts) != 0) {
        log_fatal("Unable to get precise time");
        return NULL;
    }
    struct tm tm;
#ifdef _WIN32
    errno_t result = localtime_s(&tm, &ts.tv_sec);
    if (result != 0) {
        char errmsg[1024] = "Error getting time: ";
        uv_strerror_r(errno, errmsg + strlen(errmsg), sizeof(errmsg) - strlen(errmsg));
        log_warn("%s", errmsg);
        return NULL;
    }
#else
    time_t seconds = (time_t)ts.tv_sec;
    localtime_r(&seconds, &tm);
#endif
    char dt[32];    // = "YYYY-MM-ddTHH:mm:ss.SSS+0000";
    strftime(dt, 32, "%Y-%m-%dT%H:%M:%S.000%z", &tm);
    sprintf(dt + 20, "%03hu%s", (unsigned short)(ts.tv_nsec / 1000000), dt + 23);

    yyjson_mut_obj_add_str(doc, root, "datetime", dt);

    // Actual topology
    yyjson_mut_val *j_actors = yyjson_mut_obj(doc);
    yyjson_mut_obj_add_val(doc, root, "actors", j_actors);
#ifdef ACTON_DB
    // TODO: implement similar option but local only
    for(snode_t * crt = HEAD(db->actors); crt!=NULL; crt = NEXT(crt))
    {
        actor_descriptor * a = (actor_descriptor *) crt->value;

        char a_id_str[21]; // up to length of unsigned long long
        snprintf(a_id_str, 21, "%lld", (unsigned long long)a->actor_id);
        yyjson_mut_val *act_id = yyjson_mut_strcpy(doc, a_id_str);

        yyjson_mut_val *j_a = yyjson_mut_obj(doc);
        yyjson_mut_obj_put(j_actors, act_id, j_a);
        yyjson_mut_obj_add_str(doc, j_a, "rts", a->host_rts->id);
        yyjson_mut_obj_add_str(doc, j_a, "local", a->is_local?"yes":"no");
        yyjson_mut_obj_add_str(doc, j_a, "status", Actor_status_name[a->status]);
    }
#endif

    const char *json = yyjson_mut_write(doc, 0, NULL);
    yyjson_mut_doc_free(doc);
    return json;
}

#ifdef ACTON_THREADS
void *$mon_log_loop(void *period) {
    log_info("Starting monitor log, with %d second(s) period, to: %s", (int)(intptr_t)period, mon_log_path);

#if defined(IS_MACOS)
    pthread_setname_np("Monitor Log");
#else
    pthread_setname_np(pthread_self(), "Monitor Log");
#endif

    FILE *f;
    f = fopen(mon_log_path, "w");
    if (!f) {
        fprintf(stderr, "ERROR: Unable to open RTS monitor log file (%s) for writing\n", mon_log_path);
        exit(1);
    }

    while (1) {
        const char *json = stats_to_json();
        fputs(json, f);
        fputs("\n", f);
        if (rts_exit > 0) {
            log_info("Shutting down RTS Monitor log thread.");
            break;
        }

        pthread_mutex_lock(&rts_exit_lock);
        struct timespec ts;
        clock_gettime(CLOCK_REALTIME, &ts);
        ts.tv_sec += (intptr_t)period;
        pthread_cond_timedwait(&rts_exit_signal, &rts_exit_lock, &ts);
        pthread_mutex_unlock(&rts_exit_lock);
    }
    fclose(f);
    return NULL;
}


void *$mon_socket_loop() {
    log_info("Starting monitor socket listen on %s", mon_socket_path);

#if defined(IS_MACOS)
    pthread_setname_np("Monitor Socket");
#else
    pthread_setname_np(pthread_self(), "Monitor Socket");
#endif

#ifdef _WIN32
    // TODO: implement on windows!?
#else
    int s, client_sock, len;
    struct sockaddr_un local, remote;
    char q[100];

    if ((s = socket(AF_UNIX, SOCK_STREAM, 0)) == -1) {
        fprintf(stderr, "ERROR: Unable to create Monitor Socket\n");
        exit(1);
    }

    local.sun_family = AF_UNIX;
    strcpy(local.sun_path, mon_socket_path);
    unlink(local.sun_path);
    len = sizeof(local.sun_path) + sizeof(local.sun_family);
    if (bind(s, (struct sockaddr *)&local, len) == -1) {
        fprintf(stderr, "ERROR: Unable to bind to Monitor Socket\n");
        exit(1);
    }

    if (listen(s, 5) == -1) {
        fprintf(stderr, "ERROR: Unable to listen on Monitor Socket\n");
        exit(1);
    }

    while (1) {
        socklen_t t = sizeof(remote);
        if ((client_sock = accept(s, (struct sockaddr *)&remote, &t)) == -1) {
            perror("accept");
            exit(1);
        }

        int n;
        char rbuf[64], *buf_base, *str;
        ssize_t bytes_read;
        size_t buf_used = 0, len;
        while (1) {
            bytes_read = recv(client_sock, &rbuf[buf_used], sizeof(rbuf) - buf_used, 0);
            if (bytes_read <= 0)
                break;
            buf_used += bytes_read;

            buf_base = rbuf;
            while (1) {
                if (buf_used == 0)
                    break;
                int r = netstring_read(&buf_base, &buf_used, &str, &len);
                if (r != 0) {
                    log_info("Mon socket: Error reading netstring: %d", r);
                    break;
                }

                if (memcmp(str, "actors", len) == 0) {
                    const char *json = actors_to_json();
                    char *send_buf = GC_malloc_atomic(strlen(json)+14); // 14 = maximum digits for length is 9 (999999999) + : + ; + \0
                    sprintf(send_buf, "%" PRIu64 ":%s,", (uint64_t)strlen(json), json);
                    int send_res = send(client_sock, send_buf, strlen(send_buf), 0);
                    //free((void *)json);
                    //free((void *)send_buf);
                    if (send_res < 0) {
                        log_info("Mon socket: Error sending");
                        break;
                    }
                }

#ifdef ACTON_DB
                if (memcmp(str, "membership", len) == 0) {
                    const char *json = db_membership_to_json();
                    char *send_buf = GC_malloc_atomic(strlen(json)+14); // 14 = maximum digits for length is 9 (999999999) + : + ; + \0
                    sprintf(send_buf, "%" PRIu64 ":%s,", (uint64_t)strlen(json), json);
                    int send_res = send(client_sock, send_buf, strlen(send_buf), 0);
                    //free((void *)json);
                    //free((void *)send_buf);
                    if (send_res < 0) {
                        log_info("Mon socket: Error sending");
                        break;
                    }
                }
#endif

                if (memcmp(str, "WTS", len) == 0) {
                    const char *json = stats_to_json();
                    char *send_buf = GC_malloc_atomic(strlen(json)+14); // 14 = maximum digits for length is 9 (999999999) + : + ; + \0
                    sprintf(send_buf, "%" PRIu64 ":%s,", (uint64_t)strlen(json), json);
                    int send_res = send(client_sock, send_buf, strlen(send_buf), 0);
                    //free((void *)json);
                    //free((void *)send_buf);
                    if (send_res < 0) {
                        log_info("Mon socket: Error sending");
                        break;
                    }
                }
            }

            if (buf_base > rbuf && buf_used > 0)
                memmove(rbuf, buf_base, buf_used);
        }

        close(client_sock);
    }
    return NULL;
#endif
}
#endif

void rts_shutdown() {
#if defined(_WIN32) || defined(_WIN64)
#else
    restore_stdin_attr();
#endif

    rts_exit = 1;
    // 0 = main thread, rest is wthreads, thus +1
    for (int i = 0; i < NUM_THREADS; i++) {
        uv_async_send(&stop_ev[i]);
    }
}

// Defined in builtin/process.zig, next to the code that starts processes
void terminate_child_processes(void);


#ifndef _WIN32
// The crash handler prints a backtrace of every thread, which a debugger
// gets by attaching to the crashed program. While the debugger is attached,
// the program is stopped and cannot end a debugger that does not finish. A
// helper process can: the program's own file, started with
// BACKTRACE_HELPER_OPTION, runs the debugger and ends it after
// BACKTRACE_DEBUGGER_SECONDS. The crash handler starts the helper with
// posix_spawn(), which runs no atfork handlers. fork() runs those of the
// collector, which take its allocator lock, and the crashed thread may hold
// that lock.
#define BACKTRACE_HELPER_OPTION "--rts-backtrace-helper"
#define BACKTRACE_DEBUGGER_SECONDS 30
// A crashed program ends this long after the crash also when its crash
// handler is stuck, for example in a write to a pipe that nobody reads
#define CRASH_HANDLER_SECONDS 45

extern char **environ;

// The path and identity of the program's file at startup, since path
// resolution is not safe in a signal handler. The crash handler starts the
// file at the path only if it is still the same file. Another program at the
// path may not know BACKTRACE_HELPER_OPTION and would run as itself, with the
// helper's arguments as its own.
static char crash_exe_path[512] = {0};
static struct stat crash_exe_stat;
static bool crash_exe_known = false;

// Attributes for posix_spawn() in the crash handlers: the child starts with
// every signal unblocked and at its default action. They and the file actions
// are made at startup, since their init functions allocate memory on macOS.
static posix_spawnattr_t crash_spawn_attr;
// stdin from /dev/null and stdout to stderr, for the helper
static posix_spawn_file_actions_t crash_spawn_actions;

// The signals that a thread in a crash handler leaves unblocked: faults, so
// that a fault in the handler ends the program instead of running the
// faulting instruction again forever, requests to end the program, and the
// alarm that ends it after CRASH_HANDLER_SECONDS
static sigset_t crash_mask;

// The thread that handles a crash, 0 before a crash, and its signal
static _Atomic uintptr_t crash_thread = 0;
static _Atomic int crash_signal = 0;

static int init_crash_handlers() {
    size_t name_len = sizeof(crash_exe_path) - 1;
    if (uv_exepath(crash_exe_path, &name_len) != 0)
        name_len = 0;
    crash_exe_path[name_len] = 0;
    crash_exe_known = name_len > 0 && stat(crash_exe_path, &crash_exe_stat) == 0;

    sigfillset(&crash_mask);
    int unblocked[] = { SIGABRT, SIGBUS, SIGFPE, SIGILL, SIGSEGV, SIGSYS, SIGTRAP,
                        SIGHUP, SIGINT, SIGQUIT, SIGTERM, SIGALRM };
    for (size_t i = 0; i < sizeof(unblocked) / sizeof(unblocked[0]); i++)
        sigdelset(&crash_mask, unblocked[i]);

    sigset_t none, all;
    sigemptyset(&none);
    sigfillset(&all);
    sigdelset(&all, SIGKILL);
    sigdelset(&all, SIGSTOP);
    int err;
    if ((err = posix_spawnattr_init(&crash_spawn_attr))
        || (err = posix_spawnattr_setflags(&crash_spawn_attr, POSIX_SPAWN_SETSIGMASK | POSIX_SPAWN_SETSIGDEF))
        || (err = posix_spawnattr_setsigmask(&crash_spawn_attr, &none))
        || (err = posix_spawnattr_setsigdefault(&crash_spawn_attr, &all))
        || (err = posix_spawn_file_actions_init(&crash_spawn_actions))
        || (err = posix_spawn_file_actions_addopen(&crash_spawn_actions, STDIN_FILENO, "/dev/null", O_RDONLY, 0))
        || (err = posix_spawn_file_actions_adddup2(&crash_spawn_actions, STDERR_FILENO, STDOUT_FILENO)))
        return err;
    return 0;
}

// The rest of the crash handling runs in signal handlers and uses only
// functions that are safe there. It writes to stderr without stdio, since the
// crashed thread may hold the lock of stderr.
static void crash_write(const char *s) {
    size_t len = strlen(s);
    while (len > 0) {
        ssize_t n = write(STDERR_FILENO, s, len);
        if (n < 0 && errno == EINTR)
            continue;
        if (n <= 0)
            return;
        s += n;
        len -= (size_t)n;
    }
}

// Put the digits of n in base 10 or 16 at the end of buf, which holds 24
// bytes, and return where they start
static char *format_uint(char buf[24], uint64_t n, unsigned base) {
    char *p = buf + 23;
    *p = 0;
    do {
        *--p = "0123456789abcdef"[n % base];
        n /= base;
    } while (n);
    return p;
}

static void write_crash_reason(const char *before, int signum) {
    if (signum != SIGILL && signum != SIGSEGV)
        return;
    crash_write(before);
    crash_write(signum == SIGILL ? "ERROR: illegal instruction\n" : "ERROR: segmentation fault\n");
}

// End the program with signum at its default action, which dumps core where
// enabled and gives the exit status of a crash. Every crash handler is
// restored first, which gives macOS its crash report and keeps an abort from
// coming back to one.
static void crash_exit(int signum) {
    struct sigaction sa;
    memset(&sa, 0, sizeof(sa));
    sa.sa_handler = SIG_DFL;
    sigemptyset(&sa.sa_mask);
    sigaction(SIGABRT, &sa, NULL);
    sigaction(SIGILL, &sa, NULL);
    sigaction(SIGSEGV, &sa, NULL);
    sigset_t set;
    sigemptyset(&set);
    sigaddset(&set, signum);
    pthread_sigmask(SIG_UNBLOCK, &set, NULL);
    raise(signum);
    _exit(128 + signum);
}

static void crash_alarm_handler(int signum) {
    crash_exit(atomic_load(&crash_signal));
}

// Start to handle a crash. The first thread to crash goes on. A fault in its
// crash handler ends the program at once, and other threads that crash wait
// for the first one to end the program.
static void begin_crash(int signum) {
    pthread_sigmask(SIG_SETMASK, &crash_mask, NULL);
    uintptr_t self = (uintptr_t)pthread_self();
    uintptr_t first = 0;
    if (!atomic_compare_exchange_strong(&crash_thread, &first, self)) {
        if (first == self)
            crash_exit(signum);
        for (;;)
            pause();
    }
    atomic_store(&crash_signal, signum);
    // The handlers of the requests to end the program start a shutdown that
    // waits for the crashed thread. Let the requests end the program at once,
    // unless it ignores them.
    struct sigaction sa;
    memset(&sa, 0, sizeof(sa));
    sa.sa_handler = SIG_DFL;
    sigemptyset(&sa.sa_mask);
    int requests[] = { SIGHUP, SIGINT, SIGQUIT, SIGTERM };
    for (size_t i = 0; i < sizeof(requests) / sizeof(requests[0]); i++) {
        struct sigaction old;
        if (sigaction(requests[i], NULL, &old) == 0 && old.sa_handler != SIG_IGN)
            sigaction(requests[i], &sa, NULL);
    }
    restore_stdin_attr();
    terminate_child_processes();
}

// Print a backtrace of every thread, from the helper
static void print_trace() {
    if (!crash_exe_known) {
        crash_write("Unable to get detailed backtrace: the path of the program is unknown\n");
        return;
    }
    struct stat st;
    if (stat(crash_exe_path, &st) != 0
        || st.st_dev != crash_exe_stat.st_dev || st.st_ino != crash_exe_stat.st_ino
        || st.st_size != crash_exe_stat.st_size || st.st_mtime != crash_exe_stat.st_mtime) {
        crash_write("Unable to get detailed backtrace: ");
        crash_write(crash_exe_path);
        crash_write(" has changed since the program started\n");
        return;
    }
#ifdef __linux__
    // Let the debugger, which is not an ancestor of this process, attach
    prctl(PR_SET_PTRACER, PR_SET_PTRACER_ANY, 0, 0, 0);
#endif
    char pid_buf[24];
    char *argv[] = { crash_exe_path, (char *)BACKTRACE_HELPER_OPTION, format_uint(pid_buf, (uint64_t)getpid(), 10), NULL };
    pid_t helper;
    if (posix_spawn(&helper, crash_exe_path, &crash_spawn_actions, &crash_spawn_attr, argv, environ) != 0) {
        crash_write("Unable to get detailed backtrace: unable to start ");
        crash_write(crash_exe_path);
        crash_write("\n");
        return;
    }
    while (waitpid(helper, NULL, 0) == -1 && errno == EINTR)
        ;
}

void launch_debugger(int signum) {
    begin_crash(signum);
    crash_write("\nERROR: This is the automatic debug launcher for ");
    crash_write(appname);
    crash_write("\n");
    write_crash_reason("\n", signum);
    crash_write("Starting interactive debugger...\n");
#ifdef __linux__
    prctl(PR_SET_PTRACER, PR_SET_PTRACER_ANY, 0, 0, 0);
#endif
    char pid_buf[24], thread_buf[24];
    char findthread[40] = "thread find 0x";
    const char *thread = format_uint(thread_buf, (uintptr_t)pthread_self(), 16);
    memcpy(findthread + strlen(findthread), thread, strlen(thread) + 1);
    char *argv[] = { "gdb", "--quiet", "-n", "-ex", "set confirm off", "-ex", findthread, crash_exe_path,
                     format_uint(pid_buf, (uint64_t)getpid(), 10), NULL };
    pid_t debugger;
    if (posix_spawnp(&debugger, "gdb", NULL, &crash_spawn_attr, argv, environ) == 0) {
        while (waitpid(debugger, NULL, 0) == -1 && errno == EINTR)
            ;
    } else {
        crash_write("Unable to get detailed backtrace using lldb or gdb\n");
    }
    crash_exit(signum);
}

void crash_handler(int signum) {
    begin_crash(signum);
    struct sigaction sa;
    memset(&sa, 0, sizeof(sa));
    sa.sa_handler = crash_alarm_handler;
    sigemptyset(&sa.sa_mask);
    sigaction(SIGALRM, &sa, NULL);
    alarm(CRASH_HANDLER_SECONDS);

    crash_write("\nERROR: This is the automatic crash handler for ");
    crash_write(appname);
    crash_write("\n");
    write_crash_reason("", signum);
    crash_write("NOTE: this is likely a bug in acton, please report this at:\n");
    crash_write("NOTE: https://github.com/actonlang/acton/issues/new\n");
    crash_write("NOTE: include the backtrace printed below between -- 8< -- lines\n");

    crash_write("\n-- 8< --------- BACKTRACE --------------------\n");
    print_trace();
    crash_write("\n-- 8< --------- END BACKTRACE ----------------\n");

    write_crash_reason("\n", signum);
    crash_write("NOTE: this is likely a bug in acton, please report this at:\n");
    crash_write("NOTE: https://github.com/actonlang/acton/issues/new\n");
    crash_write("NOTE: include the backtrace printed above between -- 8< -- lines\n");

    crash_exit(signum);
}

static uint64_t helper_clock_ms() {
    struct timespec ts;
    clock_gettime(CLOCK_MONOTONIC, &ts);
    return (uint64_t)ts.tv_sec * 1000 + (uint64_t)ts.tv_nsec / 1000000;
}

// The helper process, which the crash handler starts as
//   <program> BACKTRACE_HELPER_OPTION <process ID of the crashed program>
// main() calls it before anything else. It is an ordinary process, with one
// thread and without the collector.
static int backtrace_helper(int argc, char **argv) {
    char *end = NULL;
    long crashed = argc == 3 ? strtol(argv[2], &end, 10) : 0;
    // Only the crashed program starts the helper, as its child
    if (crashed <= 1 || *end != 0 || crashed != getppid())
        return 1;
    pid_t debugger = fork();
    if (debugger == -1) {
        fprintf(stderr, "Unable to get detailed backtrace: %s\n", strerror(errno));
        return 1;
    }
    if (debugger == 0) {
        execlp("lldb", "lldb", "-p", argv[2], "--batch", "-o", "thread backtrace all", "-o", "exit", "--one-line-on-crash", "exit", argv[0], NULL);
        execlp("gdb", "gdb", "--quiet", "--batch", "-n", "-ex", "set confirm off", "-ex", "set pagination off", "-ex", "set debuginfod enabled off", "-ex", "thread", "-ex", "thread apply all backtrace full", argv[0], argv[2], NULL);
        fprintf(stderr, "Unable to get detailed backtrace using lldb or gdb\n");
        _exit(127); /* If lldb/gdb failed to start */
    }
    uint64_t deadline = helper_clock_ms() + BACKTRACE_DEBUGGER_SECONDS * 1000;
    while (waitpid(debugger, NULL, WNOHANG) == 0) {
        // When the crashed program has ended, this process has another parent
        if (getppid() != crashed) {
            kill(debugger, SIGKILL);
            return 0;
        }
        if (helper_clock_ms() >= deadline) {
            kill(debugger, SIGKILL);
            waitpid(debugger, NULL, 0);
            fprintf(stderr, "\nStopped the debugger after %d seconds\n", BACKTRACE_DEBUGGER_SECONDS);
            break;
        }
        struct timespec pause_time = { 0, 10 * 1000 * 1000 };
        nanosleep(&pause_time, NULL);
    }
#ifdef __linux__
    // A debugger that ends right after it attached leaves the SIGSTOP of the
    // attach to the program, which then stops for good. SIGCONT discards the
    // SIGSTOP or ends the stop. On macOS, debugserver attaches for lldb,
    // detaches when lldb has ended, and then lets the program run. A SIGCONT
    // that comes before it has detached can leave the program stopped.
    if (getppid() == crashed)
        kill(crashed, SIGCONT);
#endif
    return 0;
}

void sigint_handler(int signum) {
    if (rts_exit == 0) {
        log_info("Received SIGINT, shutting down gracefully...");
        rts_shutdown();
    } else {
        log_info("Received SIGINT during graceful shutdown, exiting immediately");
        exit(return_val);
    }
}

void sigterm_handler(int signum) {
    if (rts_exit == 0) {
        log_info("Received SIGTERM, shutting down gracefully...");
        rts_shutdown();
    } else {
        log_info("Received SIGTERM during graceful shutdown, exiting immediately");
        exit(return_val);
    }
}

// SIGHUP and SIGQUIT end the process as they do without a handler, after the
// terminal settings of stdin are restored and the children started with
// terminate_on_exit get SIGTERM.
void sighup_sigquit_handler(int signum) {
    restore_stdin_attr();
    terminate_child_processes();
    signal(signum, SIG_DFL);
    kill(getpid(), signum);
}
#endif

void check_uv_fatal(int status, char msg[]) {
    if (status == 0)
        return;

    char errmsg[1024];
    snprintf(errmsg, sizeof(errmsg), "%s", msg);
    uv_strerror_r(status, errmsg+strlen(errmsg), sizeof(errmsg)-strlen(errmsg));
    log_fatal("%s", errmsg);
    exit(1);
}


struct option {
    const char *name;
    const char *arg_name;
    int         val;
    const char *desc;
};


void print_help(struct option *opt) {
    printf("The Acton RTS reads and consumes the following options and arguments. All\n" \
           "other parameters are passed verbatim to the Acton application. Option\n" \
           "arguments can be passed either with --rts-option=ARG or --rts-option ARG\n\n");
    while (opt->name) {
        char optarg[64];

        sprintf(optarg, "%s%s%s", opt->name, opt->arg_name?"=":"", opt->arg_name?opt->arg_name:"");
        printf("  --%-30s  %s\n", optarg, opt->desc);
        opt++;
    }
    printf("\n");
    exit(0);
}

#ifdef ACTON_GC_DISABLE_THP
static void GC_CALLBACK gc_disable_thp(void *space, size_t size) {
    // Called with the GC allocator lock held, including failed allocations.
    if (space && madvise(space, size, MADV_NOHUGEPAGE) != 0) {
        static const char message[] = "Acton RTS: gc_disable_thp: MADV_NOHUGEPAGE failed\n";
        (void)write(STDERR_FILENO, message, sizeof(message) - 1);
        _exit(1);
    }
}
#endif

#ifdef _WIN32
// The collector's abort function on Windows. On a fatal error the collector
// calls it with the message and, if it returns, calls DebugBreak(), which can
// bring up Windows' crash or debugger dialog and keep the process waiting
// there. gc_abort writes the message and CR LF to stderr, the line end that
// the C runtime's text mode gives the collector's other output, and ends the
// process at once with exit code 3, the code with which abort() exits when it
// does not call Windows Error Reporting. The collector may call it with the
// allocator lock held and with the world stopped, so it writes with WriteFile
// on the stderr handle, without the C runtime's locks and without allocating.
// When the collector runs out of memory, it calls gc_abort with NULL and then
// exit(1), so gc_abort returns for NULL.
static void GC_CALLBACK gc_abort(const char *msg) {
    if (msg == NULL)
        return;
    HANDLE h = GetStdHandle(STD_ERROR_HANDLE);
    if (h != NULL && h != INVALID_HANDLE_VALUE) {
        DWORD n;
        WriteFile(h, msg, (DWORD)strlen(msg), &n, NULL);
        WriteFile(h, "\r\n", 2, &n, NULL);
    }
    TerminateProcess(GetCurrentProcess(), 3);
}
#endif

void DaveNull () {}

// The GC mode: ordinary, or generational, which collects the young objects
// in minor collections and marks every collection in world-stopped parallel
// steps with a target length of ACTON_GC_PAUSE_MS milliseconds (default 50,
// 0 for one stop per collection). ACTON_GC_MODE=ordinary|generational
// overrides the gc_mode build option. ACTON_GC_CHECK=1 selects generational
// mode with the collector's write-barrier checker, a small allocation budget
// and steps of 1 ms, so that a test run has many collections, and exits with
// status 70 after a collection that finds a store without its barrier. The
// RTS sets the collector's environment variables before GC_INIT, unless they
// are set already, and removes them again after it, so that child processes
// choose their own mode.
#define GC_ENV_MAX 4
static const char *gc_env_set[GC_ENV_MAX];
static int gc_env_nset = 0;

static void gc_env_default(const char *name, const char *value) {
    if (getenv(name) != NULL || gc_env_nset == GC_ENV_MAX)
        return;
#ifdef _WIN32
    _putenv_s(name, value);
#else
    setenv(name, value, 1);
#endif
    gc_env_set[gc_env_nset++] = name;
}

static void gc_env_restore(void) {
    for (int i = 0; i < gc_env_nset; i++) {
#ifdef _WIN32
        _putenv_s(gc_env_set[i], "");
#else
        unsetenv(gc_env_set[i]);
#endif
    }
    gc_env_nset = 0;
}

static bool gc_env_flag(const char *name) {
    const char *s = getenv(name);
    return s != NULL && *s != '\0' && strcmp(s, "0") != 0;
}

// A pause target in milliseconds: digits, optionally with a fraction.
static bool gc_valid_pause(const char *s) {
    const char *p = s;
    while (*p >= '0' && *p <= '9')
        p++;
    if (p == s)
        return false;
    if (*p == '.') {
        const char *f = ++p;
        while (*p >= '0' && *p <= '9')
            p++;
        if (p == f)
            return false;
    }
    return *p == '\0';
}

static void gc_select_mode(void) {
    bool check = gc_env_flag("ACTON_GC_CHECK");
    bool generational = ACTON_GC_MODE_GENERATIONAL;
    const char *mode = getenv("ACTON_GC_MODE");
    if (mode != NULL && *mode != '\0') {
        if (strcmp(mode, "generational") == 0)
            generational = true;
        else if (strcmp(mode, "ordinary") == 0)
            generational = false;
        else {
            fprintf(stderr, "Acton RTS: ACTON_GC_MODE must be ordinary or generational, not %s\n", mode);
            exit(1);
        }
    }
    if (check) {
        if (mode != NULL && strcmp(mode, "ordinary") == 0) {
            fprintf(stderr, "Acton RTS: ACTON_GC_CHECK=1 needs generational mode\n");
            exit(1);
        }
        generational = true;
    }
    if (!generational)
        return;
    const char *pause = getenv("ACTON_GC_PAUSE_MS");
    if (pause == NULL || *pause == '\0')
        pause = check ? "1" : "50";
    else if (!gc_valid_pause(pause)) {
        fprintf(stderr, "Acton RTS: ACTON_GC_PAUSE_MS must be a number of milliseconds, not %s\n", pause);
        exit(1);
    }
    if (strspn(pause, "0.") == strlen(pause))
        pause = "999999";  // GC_TIME_UNLIMITED: one stop per collection
    gc_env_default("GC_ENABLE_INCREMENTAL", "1");
    gc_env_default("GC_PAUSE_TIME_TARGET", pause);
    if (check) {
        gc_env_default("GC_WBAR_VERIFY", "1");
        gc_env_default("GC_ALLOC_BUDGET_PERCENT", "20");
    }
}

#ifndef _WIN32
#include <dlfcn.h>
#endif
// Names the class of an object that the write-barrier checker reports: the
// name of the symbol that starts at the address in the object's first word,
// which for an instance of a class is the methods table of its class, if
// dladdr finds one, else NULL (always on Windows).
static const char *GC_CALLBACK gc_wbar_describe(const void *obj, size_t size) {
#ifndef _WIN32
    Dl_info info;
    const void *cls = size >= sizeof(void *) ? *(void *const *)obj : NULL;
    if (cls != NULL && GC_base((void *)cls) == NULL && dladdr(cls, &info) != 0
            && info.dli_saddr == cls && info.dli_sname != NULL)
        return info.dli_sname;
#else
    (void)obj;
    (void)size;
#endif
    return NULL;
}

#ifndef _WIN32
// Raise the soft limit on open files to the hard limit. Systems set a low
// soft limit (256 on macOS, 1024 on most Linux systems) for programs that
// pass file descriptors to select(), whose fd_set holds only those below
// FD_SETSIZE. Acton waits on file descriptors with libuv, and each worker
// thread has a libuv loop with file descriptors of its own. To keep a lower
// limit, lower the hard limit. Child processes inherit the raised limit.
static void raise_open_file_limit(void) {
    struct rlimit lim;
    if (getrlimit(RLIMIT_NOFILE, &lim) != 0 || lim.rlim_cur == lim.rlim_max)
        return;
    lim.rlim_cur = lim.rlim_max;
#ifdef __APPLE__
    // macOS refuses a soft limit above kern.maxfilesperproc, also when the
    // hard limit is RLIM_INFINITY
    int max_files;
    size_t len = sizeof(max_files);
    if (sysctlbyname("kern.maxfilesperproc", &max_files, &len, NULL, 0) == 0
        && lim.rlim_cur > (rlim_t)max_files)
        lim.rlim_cur = (rlim_t)max_files;
#endif
    setrlimit(RLIMIT_NOFILE, &lim);
}

// A program started with stdin, stdout or stderr closed would get the first
// files that the RTS and libuv open on those file descriptors: stdin would
// read from one of them and print would write to another. libuv also asserts
// that it never closes file descriptors 0 to 2, and aborts at exit when one of
// its own is among them. Open /dev/null on each one that is closed, before
// anything else opens a file.
static void open_closed_stdio(void) {
    for (int fd = STDIN_FILENO; fd <= STDERR_FILENO; fd++) {
        if (fcntl(fd, F_GETFD) != -1 || errno != EBADF)
            continue;
        // open() takes the lowest free file descriptor, which is fd
        if (open("/dev/null", O_RDWR) < 0) {
            fprintf(stderr, "ERROR: Unable to open /dev/null on closed file descriptor %d: %s\n", fd, strerror(errno));
            exit(1);
        }
    }
}
#endif

int main(int argc, char **argv) {
#ifndef _WIN32
    if (argc > 1 && strcmp(argv[1], BACKTRACE_HELPER_OPTION) == 0)
        return backtrace_helper(argc, argv);
    open_closed_stdio();
#endif
#ifdef ACTON_THREADS
    // Match the stack available to workers in macOS executables. Keep finite
    // increases from ulimit, but never copy an unlimited or huge main stack
    // into every worker: pthread_create can fail to reserve that much space.
    uint64_t primary_thread_stack_size = 0;
#if defined(IS_MACOS)
    primary_thread_stack_size = pthread_get_stacksize_np(pthread_self());
#else
    struct rlimit stack_limit;
    if (getrlimit(RLIMIT_STACK, &stack_limit) == 0 && stack_limit.rlim_cur != RLIM_INFINITY)
        primary_thread_stack_size = stack_limit.rlim_cur;
#endif
    uint64_t target_thread_stack_size = REQUIRED_STACK_SIZE > primary_thread_stack_size ? REQUIRED_STACK_SIZE : primary_thread_stack_size;
    if (target_thread_stack_size > MAX_STACK_SIZE)
        target_thread_stack_size = MAX_STACK_SIZE;

    pthread_attr_t ss_attr;
    int err = pthread_attr_init(&ss_attr);
    if (err) {
        fprintf(stderr, "ERROR: pthread_attr_init failed: %s\n", strerror(err));
        exit(1);
    }
    err = pthread_attr_setstacksize(&ss_attr, (size_t)target_thread_stack_size);
    if (err) {
        fprintf(stderr, "ERROR: pthread_attr_setstacksize failed: %s\n", strerror(err));
        exit(1);
    }

#ifdef __GLIBC__
    // GC marker threads and library threads initialize their own attributes.
    // Bound glibc's inherited default before either kind can be created.
    err = pthread_setattr_default_np(&ss_attr);
    if (err) {
        fprintf(stderr, "ERROR: pthread_setattr_default_np failed: %s\n", strerror(err));
        exit(1);
    }
#endif
#endif
#ifndef _WIN32
    raise_open_file_limit();
#endif
    init_counter();
    init_clock();
    int ddb_no_host = 0;
    char **ddb_host = NULL;
    char *rts_host = "localhost";
    int ddb_port = 32000;
    int ddb_replication = 3;
    int rts_node_id = -1;
    int rts_rack_id = -1;
    int rts_dc_id = -1;
    int new_argc = argc;
    int cpu_pin;
    uv_cpu_info_t* cpu_infos;
    int num_cores;
    bool perf_requested = false;
    bool mon_on_exit = false;
    bool auto_backtrace = true;
    bool interactive_backtrace = false;
    char *log_path = NULL;
    char *wthreads_arg = NULL;
    FILE *logf = NULL;
    bool log_stderr = false;

    appname = argv[0];
    pid = getpid();

    log_set_quiet(true);
    /*
     * Parse before GC startup so performance events reach all runtime threads.
     * The RTS has its own command line arguments, all prefixed with --rts-,
     * which we need to parse out. The remainder of
     * the arguments should be passed on to the Acton program, thus we need to
     * fiddle with argv. To avoid modifying argv in place, we create a new argc
     * and argv which we bootstrap the Acton program with. The special -- means
     * to stop scanning for options, and any argument following it will be
     * passed verbatim.
     * For example (note the duplicate --rts-verbose)
     *   Command line    : ./app foo --rts-verbose --bar --rts-verbose
     *   Application sees: [./app, foo, --bar]
     * Using -- to pass verbatim arguments:
     *   Command line    : ./app foo --rts-verbose --bar -- --rts-verbose
     *   Application sees: [./app, foo, --bar, --, --rts-verbose]
     *
     * We support both styles of providing an option argument, e.g.:
     *    ./app --rts-wthreads 8
     *    ./app --rts-wthreads=8
     * Optional arguments aren't supported, an option either takes a required
     * argument or it does not.
     */
    static struct option long_options[] = {
        {"rts-bt-dbg", NULL, 'x', "Interactively debug on SIGILL / SIGSEGV"},
        {"rts-debug", NULL, 'd', "RTS debug, requires program to be compiled with --debug"},
        {"rts-ddb-host", "HOST", 'h', "DDB hostname"},
        {"rts-ddb-port", "PORT", 'p', "DDB port [32000]"},
        {"rts-ddb-replication", "FACTOR", 'r', "DDB replication factor [3]"},
        {"rts-node-id", "ID", 'i', "RTS node ID"},
        {"rts-rack-id", "RACK", 'R', "RTS rack ID"},
        {"rts-dc-id", "DATACENTER", 'D', "RTS datacenter ID"},
        {"rts-host", "RTSHOST", 'N', "RTS hostname"},
        {"rts-help", NULL, 'H', "Show this help"},
        {"rts-mon-log-path", "PATH", 'l', "Path to RTS mon stats log"},
        {"rts-mon-log-period", "PERIOD", 'k', "Periodicity of writing RTS mon stats log entry"},
        {"rts-mon-on-exit", NULL, 'E', "Print RTS mon stats to stdout on exit"},
        {"rts-mon-socket-path", "PATH", 'm', "Path to unix socket to expose RTS mon stats"},
        {"rts-no-bt", NULL, 'B', "Disable automatic backtrace"},
        {"rts-perf", NULL, 'P', "Enable process hardware performance counters"},
        {"rts-log-path", "PATH", 'L', "Path to RTS log"},
        {"rts-log-stderr", NULL, 's', "Log to stderr in addition to log file"},
        {"rts-verbose", NULL, 'v', "Enable verbose RTS output"},
        {"rts-wthreads", "COUNT", 'w', "Number of worker threads [#CPU cores]"},
        {NULL, 0, 0}
    };
    // length of long_options array
    #define OPTLEN (sizeof(long_options) / sizeof(long_options[0]) - 1)

    int ch = 0;
    // where we map current (i) argc position into new_argc
    int new_argc_dst = 1;
    // stop scanning once we've seen '--', passing the rest verbatim
    int opt_scan = 1;
    char **new_argv = acton_malloc((argc+1) * sizeof *new_argv);
    new_argv[0] = argv[0];
    char *optarg = NULL;
    for (int i = 1; i < argc; i++) {
        ch = 0;
        optarg = NULL;
        if (strcmp(argv[i], "--") == 0) opt_scan = 0;
        if (opt_scan) {
            for (int j=0; j<OPTLEN; j++) {
                size_t name_len = strlen(long_options[j].name);
                if (strncmp(argv[i], "--", 2) == 0
                    && strncmp(argv[i]+2, long_options[j].name, name_len) == 0
                    && (argv[i][2+name_len] == '\0'
                        || (long_options[j].arg_name && argv[i][2+name_len] == '='))) {
                    // argv[i] matches one of our options!
                    ch = long_options[j].val;
                    new_argc--;
                    if (long_options[j].arg_name) {
                        if (strlen(argv[i]) > 2+strlen(long_options[j].name)
                            && argv[i][2+strlen(long_options[j].name)] == '=') {
                            // option argument is in --opt=arg style, so dig out
                            optarg = (char *)argv[i]+(2+strlen(long_options[j].name)+1);
                        } else {
                            // argument has to be next in argv
                            if (i+1 == argc) { // check we are not at end
                                fprintf(stderr, "ERROR: --%s requires an argument.\n", long_options[j].name);
                                exit(1);
                            }
                            i++;
                            optarg = argv[i];
                            new_argc--;
                        }
                    }
                    break;
                }
            }
        }
        if (!ch) { // Didn't identify one of our options, so pass through
            new_argv[new_argc_dst++] = argv[i];
            continue;
        }

        switch (ch) {
            case 'B':
                auto_backtrace = false;
                break;
            case 'd':
                #ifndef DEV
                fprintf(stderr, "ERROR: RTS debug not supported.\n");
                fprintf(stderr, "HINT: Recompile this program using: acton --debug ...\n");
                exit(1);
                #endif
                log_set_quiet(false);
                if (log_get_level() > LOG_DEBUG)
                    log_set_level(LOG_DEBUG);
                rts_debug = 1;
                // Enabling rts debug implies verbose RTS output too
                rts_verbose = 10;
                break;
            case 'E':
                mon_on_exit = true;
                break;
            case 'H':
                print_help(long_options);
                break;
            case 'h':
                ddb_host = acton_realloc(ddb_host, ++ddb_no_host * sizeof *ddb_host);
                ddb_host[ddb_no_host-1] = optarg;
                break;
            case 'k':
                mon_log_period = atoi(optarg);
                break;
            case 'L':
                log_path = optarg;
                break;
            case 'l':
                mon_log_path = optarg;
                break;
            case 'm':
                mon_socket_path = optarg;
                break;
            case 'P':
                perf_requested = true;
                break;
            case 'p':
                ddb_port = atoi(optarg);
                break;
            case 'r':
                ddb_replication = atoi(optarg);
                break;
            case 'i':
                rts_node_id = atoi(optarg);
                break;
            case 'R':
                rts_rack_id = atoi(optarg);
                break;
            case 'D':
                rts_dc_id = atoi(optarg);
                break;
            case 'N':
                rts_host = acton_strdup(optarg);
                break;
            case 's':
                log_stderr = true;
                break;
            case 'v':
                if (log_get_level() > LOG_INFO)
                    log_set_level(LOG_INFO);
                rts_verbose = 1;
                break;
            case 'w':
                wthreads_arg = optarg;
                break;
            case 'x':
                interactive_backtrace = true;
                break;
        }
    }
    new_argv[new_argc] = NULL;

    rts_perf_init(perf_requested);
    // Init garbage collector and suppress warnings
#ifdef _WIN32
    GC_set_abort_func(gc_abort);
#endif
#ifdef ACTON_GC_DISABLE_THP
    GC_set_on_os_get_mem(gc_disable_thp);
#endif
    gc_select_mode();
    if (getenv("GC_WBAR_VERIFY") != NULL)
        GC_set_wbar_verify_describe(gc_wbar_describe);
    GC_INIT();
    gc_env_restore();
    acton_init_write_barrier();
    GC_set_warn_proc(DaveNull);
    acton_init_alloc();
    acton_replace_allocator(GC_malloc, GC_malloc_atomic, GC_realloc, GC_calloc, acton_noop_free, GC_strdup, GC_strndup);

    if (uv_cpu_info(&cpu_infos, &num_cores) != 0) {
        log_fatal("Unable to get CPU info");
        exit(1);
    }
    uv_free_cpu_info(cpu_infos, num_cores);
    // libuv allocates through the collector (acton_init_alloc), and
    // uv_free_cpu_info() gives the array back with GC_free(). The collector
    // scans the frame of main() for as long as the program runs, so the
    // address of the freed array would keep alive any object that is later
    // allocated there. The store is volatile so that the compiler keeps it,
    // although nothing reads the variable after it.
    *(uv_cpu_info_t *volatile *)&cpu_infos = NULL;

#ifndef _WIN32
    // Do line buffered output
    setlinebuf(stdout);

    // Signal handling
    sigfillset(&sa_hup.sa_mask);
    sigfillset(&sa_int.sa_mask);
    sigfillset(&sa_pipe.sa_mask);
    sigfillset(&sa_quit.sa_mask);
    sigfillset(&sa_term.sa_mask);
    sa_hup.sa_flags = SA_RESTART;
    sa_int.sa_flags = SA_RESTART;
    sa_pipe.sa_flags = SA_RESTART;
    sa_quit.sa_flags = SA_RESTART;
    sa_term.sa_flags = SA_RESTART;

    // Ignore SIGPIPE, like we get if the other end talking to us on the Monitor
    // socket (which is a Unix domain socket) goes away.
    sa_pipe.sa_handler = SIG_IGN;
    // Handle signals
    sa_int.sa_handler = &sigint_handler;
    sa_term.sa_handler = &sigterm_handler;
    sa_hup.sa_handler = &sighup_sigquit_handler;
    sa_quit.sa_handler = &sighup_sigquit_handler;

    if (sigaction(SIGPIPE, &sa_pipe, NULL) == -1) {
        log_fatal("Failed to install signal handler for SIGPIPE: %s", strerror(errno));
        exit(1);
    }
    if (sigaction(SIGINT, &sa_int, NULL) == -1) {
        log_fatal("Failed to install signal handler for SIGINT: %s", strerror(errno));
        exit(1);
    }
    if (sigaction(SIGTERM, &sa_term, NULL) == -1) {
        log_fatal("Failed to install signal handler for SIGTERM: %s", strerror(errno));
        exit(1);
    }
    // A SIGHUP or SIGQUIT that the process starts with ignored, like SIGHUP
    // under nohup, stays ignored.
    struct sigaction sa_old;
    sigaction(SIGHUP, NULL, &sa_old);
    if (sa_old.sa_handler != SIG_IGN && sigaction(SIGHUP, &sa_hup, NULL) == -1) {
        log_fatal("Failed to install signal handler for SIGHUP: %s", strerror(errno));
        exit(1);
    }
    sigaction(SIGQUIT, NULL, &sa_old);
    if (sa_old.sa_handler != SIG_IGN && sigaction(SIGQUIT, &sa_quit, NULL) == -1) {
        log_fatal("Failed to install signal handler for SIGQUIT: %s", strerror(errno));
        exit(1);
    }
    // glibc's sigaction() copies all 128 bytes of a sigset_t from its own
    // stack frame into sa_old.sa_mask, but the kernel fills only the first
    // 8 of them. The other 120 hold what earlier calls left on the stack
    // below main(), such as the address of the CPU info array freed above.
    // The collector scans the frame of main() for as long as the program
    // runs, so these words would keep alive any object that is later
    // allocated where they point. Nothing reads sa_old after this, so tell
    // the compiler that something might.
    memset(&sa_old, 0, sizeof(sa_old));
    __asm__ __volatile__("" : : "r"(&sa_old) : "memory");
#endif

#ifndef ACTON_THREADS
    self_actor = NULL;
#endif

    if (auto_backtrace) {
#ifndef _WIN32
        int err = init_crash_handlers();
        if (err) {
            log_fatal("Failed to prepare the crash handlers: %s", strerror(err));
            exit(1);
        }
        void (*handler)(int) = interactive_backtrace ? &launch_debugger : &crash_handler;
        sa_abrt.sa_handler = handler;
        sa_ill.sa_handler = handler;
        sa_segv.sa_handler = handler;
        // A fault in a crash handler must not be blocked: on macOS a blocked
        // fault runs the faulting instruction again forever
        sa_abrt.sa_mask = crash_mask;
        sa_ill.sa_mask = crash_mask;
        sa_segv.sa_mask = crash_mask;
        sa_abrt.sa_flags = SA_NODEFER;
        sa_ill.sa_flags = SA_NODEFER;
        sa_segv.sa_flags = SA_NODEFER;
        if (sigaction(SIGABRT, &sa_abrt, NULL) == -1) {
            log_fatal("Failed to install signal handler for SIGABRT: %s", strerror(errno));
            exit(1);
        }
        if (sigaction(SIGILL, &sa_ill, NULL) == -1) {
            log_fatal("Failed to install signal handler for SIGILL: %s", strerror(errno));
            exit(1);
        }
        if (sigaction(SIGSEGV, &sa_segv, NULL) == -1) {
            log_fatal("Failed to install signal handler for SIGSEGV: %s", strerror(errno));
            exit(1);
        }
#endif
    }

    if (log_path)
        log_set_quiet(true);
    if (rts_verbose || log_stderr)
        log_set_quiet(false);

    if (log_path) {
        logf = fopen(log_path, "w");
        if (!logf) {
            fprintf(stderr, "ERROR: Unable to open RTS log file (%s) for writing\n", log_path);
            exit(1);
        }
        log_add_fp(logf, LOG_TRACE);
    }

#ifdef ACTON_THREADS
    // The main thread only runs the actors pinned to it, so at least one
    // worker thread is needed to run the root actor
    if (wthreads_arg) {
        char *end;
        num_wthreads = strtoll(wthreads_arg, &end, 10);
        if (end == wthreads_arg || *end != '\0' || num_wthreads < 1) {
            fprintf(stderr, "ERROR: --rts-wthreads requires a whole number of at least 1, got '%s'.\n", wthreads_arg);
            exit(1);
        }
    }
    // Determine number of worker threads, normally 1:1 per CPU thread / core
    // For low core count systems we do a minimum of 4 worker threads
    if (num_wthreads == -1 && num_cores < 4) { // auto, few CPU cores, so use 4 worker threads
        num_wthreads = 4;
        cpu_pin = 0;
        log_info("Detected %d CPUs: Using %" PRId64 " worker threads, due to low CPU count. No CPU affinity used.", num_cores, num_wthreads);
    } else if (num_wthreads == -1 && num_cores >= MAX_WTHREADS) { // auto, more CPU cores than worker threads supported
        num_wthreads = MAX_WTHREADS - 1;
        cpu_pin = 1;
        log_info("Detected %d CPUs: Using %" PRId64 " worker threads, the most supported (build option max_wthreads).", num_cores, num_wthreads);
    } else if (num_wthreads == -1) { // auto, many CPU cores, use 1 worker thread per CPU core
        num_wthreads = num_cores;
        cpu_pin = 1;
        log_info("Detected %d CPUs: Using %" PRId64 " worker threads, one per CPU.", num_cores, num_wthreads);
    } else if (num_wthreads >= MAX_WTHREADS) {
        fprintf(stderr, "ERROR: Maximum of %d worker threads supported.\n", MAX_WTHREADS - 1);
        fprintf(stderr, "HINT: Run this program with fewer worker threads: %s --rts-wthreads %d\n", argv[0], MAX_WTHREADS - 1);
        fprintf(stderr, "HINT: Or raise max_wthreads in build_options in Build.act and rebuild\n");
        exit(1);
    } else {
        cpu_pin = 0;
        log_info("Detected %d CPUs: Using %" PRId64 " worker threads (manually set). No CPU affinity used.", num_cores, num_wthreads);
    }
    record_waits = mon_log_path != NULL || mon_socket_path != NULL || mon_on_exit;
#else
    log_info("Running without threads, main thread will perform all work");
    if (wthreads_arg) {
        fprintf(stderr, "ERROR: Threads disabled, provided --rts-wthreads argument has no effect.\n");
        fprintf(stderr, "HINT: You cannot compile with --no-threads and use --rts-wthreads at run time.\n");
        exit(1);
    }
    num_wthreads = 0;
#endif
    if (counter_mult)
        log_info("Worker clock: %s, %.1f MHz", counter_name, 4294967296e3 / counter_mult);
    else
        log_info("Worker clock: %s", counter_name);
    // Zeroize statistics
    for (int i=0; i < MAX_WTHREADS; i++) {
        wt_stats[i].idx = i;
        sprintf(wt_stats[i].key, "%d", i);
        wt_stats[i].state = 0;
        wt_stats[i].stack_size = 0;
        wt_stats[i].sleeps = 0;

        wt_stats[i].conts_count = 0;
        wt_stats[i].conts_sum = 0;
        wt_stats[i].conts_100ns = 0;
        wt_stats[i].conts_1us = 0;
        wt_stats[i].conts_10us = 0;
        wt_stats[i].conts_100us = 0;
        wt_stats[i].conts_1ms = 0;
        wt_stats[i].conts_10ms = 0;
        wt_stats[i].conts_100ms = 0;
        wt_stats[i].conts_1s = 0;
        wt_stats[i].conts_10s = 0;
        wt_stats[i].conts_100s = 0;
        wt_stats[i].conts_inf = 0;

        wt_stats[i].bkeep_count = 0;
        wt_stats[i].bkeep_sum = 0;
        wt_stats[i].bkeep_100ns = 0;
        wt_stats[i].bkeep_1us = 0;
        wt_stats[i].bkeep_10us = 0;
        wt_stats[i].bkeep_100us = 0;
        wt_stats[i].bkeep_1ms = 0;
        wt_stats[i].bkeep_10ms = 0;
        wt_stats[i].bkeep_100ms = 0;
        wt_stats[i].bkeep_1s = 0;
        wt_stats[i].bkeep_10s = 0;
        wt_stats[i].bkeep_100s = 0;
        wt_stats[i].bkeep_inf = 0;

        wt_stats[i].wait_count = 0;
        wt_stats[i].wait_sum = 0;
        wt_stats[i].wait_max = 0;
        wt_stats[i].wait_1us = 0;
        wt_stats[i].wait_10us = 0;
        wt_stats[i].wait_100us = 0;
        wt_stats[i].wait_1ms = 0;
        wt_stats[i].wait_10ms = 0;
        wt_stats[i].wait_100ms = 0;
        wt_stats[i].wait_1s = 0;
        wt_stats[i].wait_inf = 0;

        wt_stats[i].steal_ops = 0;
        wt_stats[i].steal_actors = 0;
        wt_stats[i].balance_ops = 0;
        wt_stats[i].balance_actors = 0;
        wt_stats[i].balance_looks = 0;
        wt_stats[i].balance_young = 0;
        wt_stats[i].balance_stale = 0;
    }
#ifdef ACTON_DB
    init_dbc_stats();
#endif
    wctxs[0] = NULL;

    for (int i=0; i <= num_wthreads; i++) {
        // libuv writes handle links and timers into the loop
        uv_loop_t *loop = acton_gc_malloc_rescanned_aligned(_Alignof(uv_loop_t), sizeof(uv_loop_t));
        check_uv_fatal(uv_loop_init(loop), "Error initializing libuv loop: ");
        uv_loops[i] = loop;
        check_uv_fatal(uv_prepare_init(loop, &poll_ev[i]), "Error initializing libuv prepare handle: ");
        check_uv_fatal(uv_prepare_start(&poll_ev[i], clear_before_poll), "Error starting libuv prepare handle: ");

        if (i == 0) {
            check_uv_fatal(uv_async_init(uv_loops[i], &stop_ev[i], main_stop_cb), "Error initializing libuv stop event: ");
            check_uv_fatal(uv_async_init(uv_loops[i], &wake_ev[i], main_wake_cb), "Error initializing libuv wake event: ");
            check_uv_fatal(uv_async_send(&wake_ev[i]), "Error sending initial work event: ");
        } else {
            check_uv_fatal(uv_async_init(uv_loops[i], &stop_ev[i], wt_stop_cb), "Error initializing libuv stop event: ");
            check_uv_fatal(uv_async_init(uv_loops[i], &wake_ev[i], wt_wake_cb), "Error initializing libuv wake event: ");
            check_uv_fatal(uv_async_send(&wake_ev[i]), "Error sending initial work event: ");
        }
    }
    aux_uv_loop = uv_loops[0];

    for (int i=0; i < NUM_RQS; i++) {
        __atomic_store_n(&rqs[i].head, NULL, __ATOMIC_RELAXED);
        rqs[i].tail = NULL;
        __atomic_store_n(&rqs[i].count, 0, __ATOMIC_RELAXED);
    }
    for (int64_t i = 0; i < MAX_WTHREADS; i++) {
        __atomic_store_n(&lrqs[i].head, NULL, __ATOMIC_RELAXED);
        lrqs[i].tail = NULL;
        __atomic_store_n(&lrqs[i].count, 0, __ATOMIC_RELAXED);
    }

#if defined(_WIN32) || defined(_WIN64)
#else
    tcgetattr(STDIN_FILENO, &old_stdin_attr);
    // rts_shutdown() restores the settings when shutdown starts, but a
    // set_stdin() running on another worker can change them after that, and
    // exit() skips rts_shutdown(). Both the return from main(), after the
    // workers have stopped, and every exit() run the atexit handlers.
    atexit(restore_stdin_attr);
#endif
    atexit(terminate_child_processes);

    // RTS startup and module is static stuff, in particular module constants
    // which are created during module init are static and do not need to be
    // scanned. We therefore use the real_malloc (not GC_malloc) so that it is
    // not traced by the GC, thus saving loads of work scanning this memory
    // over and over.
    acton_replace_allocator(malloc, malloc, realloc, calloc, acton_noop_free, strdup, strndup);
    $register_builtin();
    B___init__();
    $register_rts();

    WorkerCtx wctx = new_worker_ctx();
    wctxs[0] = wctx;
    wctx->id = 0;
    wctx->uv_loop = uv_loops[wctx->id];
    wctx->jump_top = NULL;
    wctx->actor = NULL;
    wctx->construction = NULL;
#ifdef ACTON_THREADS
    thread_wctx = wctx;
#endif
    start_keys(FIRST_KEY);
    WT_STAT_SET(wt_stats[0].stack_size, current_stack_size());

    $ROOTINIT();
    acton_replace_allocator(GC_malloc, GC_malloc_atomic, GC_realloc, GC_calloc, acton_noop_free, GC_strdup, GC_strndup);

    unsigned int seed;
    if (ddb_host) {
#ifdef ACTON_DB
        GET_RANDSEED(&seed, 0);
        log_info("Starting distributed RTS node, host=%s, node_id=%d, rack_id=%d, datacenter_id=%d", rts_host, rts_node_id, rts_rack_id, rts_dc_id);
        log_info("Using distributed database backend replication factor of %d", ddb_replication);
        char ** seed_hosts = (char **) malloc(ddb_no_host * sizeof(char *));
        int * seed_ports = (int *) malloc(ddb_no_host * sizeof(int));

        for (int i=0; i<ddb_no_host; i++) {
            // The array is malloc memory, which the GC does not scan, so the
            // names it holds are malloc memory too
            seed_hosts[i] = strdup(ddb_host[i]);
            seed_ports[i] = ddb_port;
            char *colon = strchr(seed_hosts[i], ':');
            if (colon) {
                *colon = '\0';
                seed_ports[i] = atoi(colon + 1);
            }
            log_info("Using distributed database backend (DDB): %s:%d", seed_hosts[i], seed_ports[i]);
        }
        db = get_remote_db(ddb_replication, rts_rack_id, rts_dc_id, rts_host, rts_node_id, ddb_no_host, seed_hosts, seed_ports, &seed);
        for (int i=0; i<ddb_no_host; i++)
            free(seed_hosts[i]);
        free(seed_hosts);
        free(seed_ports);
#else
        fprintf(stderr, "ERROR: DB support disabled, unable to use provided DB backend host.\n");
        fprintf(stderr, "HINT: Enable DB backend: acton --db\n");
        exit(1);
#endif
    }

    // Bootstrap can make root runnable immediately. Initialize its timer
    // before any worker can execute actor code or publish timed messages.
    timer_init(aux_uv_loop);

#ifdef ACTON_DB
    if (db) {
        snode_t* start_row = NULL, * end_row = NULL;
        log_info("Checking for existing actor state in DDB.");
        int ret = 0,  minority_status = 0, no_items = 0;
        while(!rts_exit) {
            ret = remote_read_full_table_in_txn(&start_row, &end_row, ACTORS_TABLE, &no_items, &minority_status, NULL, db);
            if(!handle_status_and_schema_mismatch(ret, minority_status, 0))
                break;
        }
        if (no_items > 0) {
            log_info("Found %d existing actors; Restoring actor state from DDB.", no_items);
            deserialize_system(start_row);
            log_info("Actor state restored from DDB.");
        } else {
            log_info("No previous state in DDB; Initializing database...\n");
            queue_callback * gqc = get_queue_callback(queue_group_message_callback);
            rtsd_printf("### initializing remote_subscribe_group(consumer_id = %d, group_id = %d)\n", (int) db->local_rts_id, (int) db->local_rts_id);
            while(!rts_exit) {
                ret = remote_subscribe_group((WORD) db->local_rts_id, NULL, NULL, (WORD) db->local_rts_id, gqc, &minority_status, db);
                if(!handle_status_and_schema_mismatch(ret, minority_status, 0)) {
                    break;
                }
            }
            int indices[] = {0};
            db_schema_t* db_schema = db_create_schema(NULL, 1, indices, 1, indices, 0, indices, 0);
            create_db_queue(TIMER_QUEUE);
            timer_consume_hd = 0;
            BOOTSTRAP(new_argc, new_argv);
            log_info("Database intialization complete.");
        }
    } else {
#endif
        BOOTSTRAP(new_argc, new_argv);
#ifdef ACTON_DB
    }
#endif

#ifdef ACTON_THREADS
    cpu_set_t cpu_set;

    log_debug("Worker thread stack size: %" PRIu64, target_thread_stack_size);

    // RTS Monitor Log
    pthread_t mon_log_thread;
    if (mon_log_path) {
        pthread_create(&mon_log_thread, &ss_attr, $mon_log_loop, (void *)(intptr_t)mon_log_period);
        if (cpu_pin) {
            CPU_ZERO(&cpu_set);
            CPU_SET(0, &cpu_set);
            pthread_setaffinity_np(mon_log_thread, sizeof(cpu_set), &cpu_set);
        }
    }

    // RTS Monitor Socket
    pthread_t mon_socket_thread;
    if (mon_socket_path) {
        pthread_create(&mon_socket_thread, &ss_attr, $mon_socket_loop, NULL);
        if (cpu_pin) {
            CPU_ZERO(&cpu_set);
            CPU_SET(0, &cpu_set);
            pthread_setaffinity_np(mon_socket_thread, sizeof(cpu_set), &cpu_set);
        }
    }

    // Start worker threads
    pthread_t threads[MAX_WTHREADS];
    // Worker threads run through 0..num_wthreads where 0 is the main thread,
    // thus we need to start 1..num_wthreads. Only need to keep track of
    // branches we start. Worker threads get no CPU affinity: a process that
    // a worker spawns inherits it, and zig then builds on a single CPU.
    for (int idx = 1; idx <= num_wthreads; idx++) {
        err = pthread_create(&threads[idx-1], &ss_attr, main_loop, (void*)(intptr_t)idx);
        if (err) {
            fprintf(stderr, "ERROR: pthread_create failed for worker %d: %s\n", idx, strerror(err));
            exit(1);
        }
    }
    sync_pause_workers_started();

    pthread_attr_destroy(&ss_attr);
#endif


    uv_check_init(aux_uv_loop, &work_ev[wctx->id]);
    work_ev[wctx->id].data = wctx;
    uv_check_start(&work_ev[wctx->id], (uv_check_cb)wt_work_cb);

    // Run the timer queue and keep track of other periodic tasks
    timer_fire();

    // Run the uv loop for the main thread
    WT_STAT_SET(wt_stats[0].state, WT_Idle);
    int r = uv_run(aux_uv_loop, UV_RUN_DEFAULT);
    WT_STAT_SET(wt_stats[0].state, WT_NoExist);

    // -- SHUTDOWN --

#ifdef ACTON_THREADS
    // Join threads
    for (int idx = 1; idx <= num_wthreads; idx++) {
        pthread_join(threads[idx-1], NULL);
    }

    pthread_mutex_lock(&rts_exit_lock);
    pthread_cond_broadcast(&rts_exit_signal);
    pthread_mutex_unlock(&rts_exit_lock);

    if (mon_log_path) {
        pthread_join(mon_log_thread, NULL);
    }

    if (mon_on_exit) {
        const char *stats_json = stats_to_json();
        printf("%s\n", stats_json);
    }
#endif

    if (logf) {
        fclose(logf);
    }

    return return_val;
}
