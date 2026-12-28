#pragma once

#include <stdio.h>
#include <stdlib.h>
#include <stdint.h>
#include <inttypes.h>
#include <stdbool.h>
#include <time.h>
#ifdef ACTON_THREADS
#include <pthread.h>
#endif
#include <setjmp.h>

#include <uv.h>

#ifdef __gnu_linux__
    #define IS_GNU_LINUX
#elif  __APPLE__ && __MACH__
    #define IS_MACOS
#endif

#include "common.h"
#include "../builtin/builtin.h"

#define MSGQ 2
#ifdef ACTON_THREADS
// Worker thread ids run from 0, the main thread, to ACTON_MAX_WTHREADS, which
// the max_wthreads build option sets. Every C file that includes this header
// must see the same value: $NEWACTOR stores SHARED_RQ in each new actor.
#define MAX_WTHREADS (ACTON_MAX_WTHREADS+1)
#define NUM_RQS (MAX_WTHREADS+1)
// The shared RQ is the top-most readyQ
#define SHARED_RQ (NUM_RQS-1)
#else
#define MAX_WTHREADS 1
#define NUM_RQS 1
#define SHARED_RQ 0
#endif

#define REQUIRED_STACK_SIZE (UINT64_C(16)*1024*1024)
#define MAX_STACK_SIZE (UINT64_C(64)*1024*1024)

#include "q.h"

extern int64_t num_wthreads;
// Each worker updates its own entry after every continuation. Entries get cache
// lines of their own, so that workers do not slow each other down.
struct wt_stat {
    unsigned int idx;          // worker thread index
    char key[10];              // thread index as string for convenience
    unsigned int state;        // current thread state
    uint64_t stack_size;       // actual stack bytes, or 0 until known
    uint64_t sleeps;           // number of times thread slept

    // Executing actor continuations is the primary work of the RTS, we measure
    // the execution time of each and count to buckets to get a rough idea of
    // how long it takes
    uint64_t conts_count; // number of executed continuations
    uint64_t conts_sum;   // nanoseconds spent running continuations
    uint64_t conts_100ns; // bucket for <100ns
    uint64_t conts_1us;   // bucket for <1us
    uint64_t conts_10us;  // bucket for <10us
    uint64_t conts_100us; // bucket for <100us
    uint64_t conts_1ms;   // bucket for <1ms
    uint64_t conts_10ms;  // bucket for <10ms
    uint64_t conts_100ms; // bucket for <100ms
    uint64_t conts_1s;     // bucket for <1s
    uint64_t conts_10s;    // bucket for <10s
    uint64_t conts_100s;   // bucket for <100s
    uint64_t conts_inf;   // bucket for <+Inf
    // Bookkeeping is the time a worker spends between continuations, and from
    // the start of its work callback to the first one: handling the result of
    // a continuation, taking locks, taking the next actor from a queue,
    // talking to the database etc
    uint64_t bkeep_count; // number of bookkeeping rounds
    uint64_t bkeep_sum;   // nanoseconds spent bookkeeping
    uint64_t bkeep_100ns; // bucket for <100ns
    uint64_t bkeep_1us;   // bucket for <1us
    uint64_t bkeep_10us;  // bucket for <10us
    uint64_t bkeep_100us; // bucket for <100us
    uint64_t bkeep_1ms;   // bucket for <1ms
    uint64_t bkeep_10ms;  // bucket for <10ms
    uint64_t bkeep_100ms; // bucket for <100ms
    uint64_t bkeep_1s;     // bucket for <1s
    uint64_t bkeep_10s;    // bucket for <10s
    uint64_t bkeep_100s;   // bucket for <100s
    uint64_t bkeep_inf;   // bucket for <+Inf
    // How long the actors this worker took from a ready queue had waited:
    // from their ready stamp (ENQ_ready) to the start of their continuation,
    // recorded only while the RTS mon output is on (record_waits in rts.c).
    // Both times have microsecond resolution, and waits are kept in
    // nanoseconds, so they are multiples of 1000. wait_1us counts the actors
    // whose two times fall in the same microsecond, and those whose
    // difference is negative, which counts as 0.
    uint64_t wait_count;  // number of actors taken
    uint64_t wait_sum;    // nanoseconds waited
    uint64_t wait_max;    // longest wait in nanoseconds
    uint64_t wait_1us;    // bucket for <1us
    uint64_t wait_10us;   // bucket for <10us
    uint64_t wait_100us;  // bucket for <100us
    uint64_t wait_1ms;    // bucket for <1ms
    uint64_t wait_10ms;   // bucket for <10ms
    uint64_t wait_100ms;  // bucket for <100ms
    uint64_t wait_1s;     // bucket for <1s
    uint64_t wait_inf;    // bucket for <+Inf
    // Actors this worker took from other workers' local queues
    uint64_t steal_ops;   // steals by this worker while it had no work
    uint64_t steal_actors;
    uint64_t balance_ops; // lrq_balance takes, with or without work
    uint64_t balance_actors;
    // Looks by lrq_balance that read another worker's local queue. Each
    // look ends in a take (balance_ops) or in one of these: balance_young
    // when that queue was empty or the actor at its head did not become
    // ready BALANCE_NS before the actor at the head of this worker's queue,
    // or before the time this worker passed to DEQ_ready when its queue is
    // empty, and balance_stale when it did but lrq_cut, under that queue's
    // lock, found no actor at its head to take.
    uint64_t balance_looks;
    uint64_t balance_young;
    uint64_t balance_stale;
} __attribute__((aligned(128)));    // see struct mpmcq
extern struct wt_stat wt_stats[MAX_WTHREADS];
// The exit code of the process
extern int return_val;
#ifndef _WIN32
// Whether the settings of the terminal of stdin were changed, which the RTS
// then puts back at exit
extern bool stdin_attr_changed;
#endif
// The names of the states of a worker, by its state
extern const char *WT_State_name[4];
// Whether the workers record how long the actors they take waited
extern bool record_waits;

// Only the worker that an entry belongs to writes it. Other threads read
// entries while the workers run (stats_to_json on the monitor threads,
// worker_stats in EnvRTS), so once the workers run, every write and every
// read by another thread of a field that the workers write is a relaxed
// atomic load or store. idx and key are written only before the workers
// start. The worker adds with a relaxed load and a relaxed store: it is the
// only writer, so it needs no atomic read-modify-write.
#define WT_STAT_ADD(f, d) \
    __atomic_store_n(&(f), __atomic_load_n(&(f), __ATOMIC_RELAXED) + (d), __ATOMIC_RELAXED)
#define WT_STAT_SET(f, v) __atomic_store_n(&(f), (v), __ATOMIC_RELAXED)
#define WT_STAT_GET(f) __atomic_load_n(&(f), __ATOMIC_RELAXED)

struct B_Msg;
struct $ConstCont;

#ifdef ACTON_THREADS
extern pthread_mutex_t sleep_lock;
extern pthread_cond_t work_to_do;

#define GET_WCTX() thread_wctx
#else
#define GET_WCTX() wctxs[0]
#endif

#ifndef ACTON_THREADS
// The actor whose continuation the program is running, or NULL when it runs
// none
extern B_Actor self_actor;
#endif

typedef struct B_Msg *B_Msg;
typedef struct $ConstCont *$ConstCont;

extern struct B_MsgG_class B_MsgG_methods;
extern struct $CatcherG_class $CatcherG_methods;
extern struct $ContG_class $DoneG_methods;
extern struct $ContG_class $FailG_methods;
extern struct $ConstContG_class $ConstContG_methods;

#define MSG_HEADER              "Msg"
#define ACTOR_HEADER            "Actor"
#define CATCHER_HEADER          "Catcher"
#define CLOS_HEADER             "Clos"

/*       Defined in builtin/__builtin__.h with wrong type for __init__
struct B_MsgG_class {
    char *$name;
    GC_word $GCdescr;
    int $class_id;
    $SuperG_class $superclass;
    void (*__init__)(B_Msg, B_Actor, $Cont, time_t, $WORD);
    void (*__serialize__)(B_Msg, $Serial$state);
    B_Msg (*__deserialize__)(B_Msg, $Serial$state);
};
*/
struct B_Msg {
    struct B_MsgG_class *$class;
    B_Msg $next;
    B_Actor $to;
    $Cont $cont;
    B_Actor $waiting;
    $WORD value;
    time_t $baseline;
    $Lock $wait_lock;
    // Ready stamp (stamp_us in rts.c), in the padding after $wait_lock: the
    // time ENQ_ready was given when it last made the actor ready to run this
    // message. That is the end of the continuation whose result the worker
    // was handling, or else a read of the worker clock by the caller.
    uint32_t $ready_us;
    $int64 $globkey;
};
// Messages are objects of the class kind, so the collector does not scan
// $baseline, microseconds since boot, and the other scalars
#define B_MsgG_GCFIELDS(F, X)                                               \
    F(struct B_Msg, $next, X) F(struct B_Msg, $to, X)                       \
    F(struct B_Msg, $cont, X) F(struct B_Msg, $waiting, X)                  \
    F(struct B_Msg, value, X) F(struct B_Msg, $baseline, X)                 \
    F(struct B_Msg, $wait_lock, X) F(struct B_Msg, $ready_us, X)            \
    F(struct B_Msg, $globkey, X)
ACTON_GC_CHECK_FIELDS(struct B_Msg, B_MsgG_GCFIELDS, 1);

struct B_Actor {
    struct B_ActorG_class *$class;
    B_Actor $next;
    B_Msg B_Msg;
    B_Msg B_Msg_tail;
    $Lock B_Msg_lock;
    $int64 $affinity;
    B_Msg $outgoing;
    B_list $newborns;                 // Initial states pending the parent's DB commit
    B_Msg $waitsfor;
    $int64 $consume_hd;
    $Catcher $catcher;
    $int64 $globkey;
};
// The field list of the actor header, which the field list of every actor
// starts with. The header holds integers between its pointers, so every
// actor is an object of the class kind, which the collector scans by the
// descriptor of its class.
#define B_ActorG_GCFIELDS(F, X)                                             \
    F(struct B_Actor, $next, X) F(struct B_Actor, B_Msg, X)                 \
    F(struct B_Actor, B_Msg_tail, X) F(struct B_Actor, B_Msg_lock, X)       \
    F(struct B_Actor, $affinity, X) F(struct B_Actor, $outgoing, X)         \
    F(struct B_Actor, $newborns, X) F(struct B_Actor, $waitsfor, X)         \
    F(struct B_Actor, $consume_hd, X) F(struct B_Actor, $catcher, X)        \
    F(struct B_Actor, $globkey, X)
ACTON_GC_CHECK_FIELDS(struct B_Actor, B_ActorG_GCFIELDS, 1);
#define B_ActorG_GCKIND ACTON_GC_KIND(struct B_Actor, B_ActorG_GCFIELDS)

struct $CatcherG_class {
    char *$name;
    GC_word $GCdescr;
    int $class_id;
    $SuperG_class $superclass;
    void (*__init__)($Catcher, $Cont);
    void (*__serialize__)($Catcher, $Serial$state);
    $Catcher (*__deserialize__)($Catcher, $Serial$state);
};
struct $Catcher {
    struct $CatcherG_class *$class;
    $Catcher $next;
    $Cont $cont;
    B_BaseException xval;
};
#define $CatcherG_GCFIELDS(F, X) \
    F(struct $Catcher, $next, X) \
    F(struct $Catcher, $cont, X) \
    F(struct $Catcher, xval, X)
ACTON_GC_CHECK_FIELDS(struct $Catcher, $CatcherG_GCFIELDS, 1);


struct $ConstContG_class {
    char *$name;
    GC_word $GCdescr;
    int $class_id;
    $SuperG_class $superclass;
    void (*__init__)($ConstCont, $WORD, $Cont);
    void (*__serialize__)($ConstCont, $Serial$state);
    $ConstCont (*__deserialize__)($ConstCont, $Serial$state);
    $R (*__call__)($ConstCont, $WORD);
};
struct $ConstCont {
    struct $ConstContG_class *$class;
    $WORD val;
    $Cont cont;
};
#define $ConstContG_GCFIELDS(F, X) \
    F(struct $ConstCont, val, X)   \
    F(struct $ConstCont, cont, X)
ACTON_GC_CHECK_FIELDS(struct $ConstCont, $ConstContG_GCFIELDS, 1);
$Cont $CONSTCONT($WORD, $Cont);

B_Msg $COMPLETED($WORD);
B_Msg $ASYNC(B_Actor, $Cont);
B_Msg $AFTER(B_float, $Cont);
B_Msg $AFTER_NOW(B_float, $Cont);
$R $AWAIT($Cont, B_Msg);

void init_db_queue(int64_t key);
void register_actor(int64_t key);

#ifdef ACTON_DB
#define INIT_DB_QUEUE(key) init_db_queue(key)
#define REGISTER_ACTOR(key) register_actor(key)
#else
#define INIT_DB_QUEUE(key)
#define REGISTER_ACTOR(key)
#endif

// The field list of an actor starts with that of the actor header, which
// names integers between pointers, so an actor is never of a count kind,
// which acton_new_gc does not allocate. The kind is an enumeration constant,
// so that the check and the allocation pass the field list once.
#define $NEWACTOR($T)       ({ enum { acton_actor_kind_ = $T ## G_GCKIND }; \
                               _Static_assert(!ACTON_GC_IS_COUNT_KIND(acton_actor_kind_), \
                                              #$T ": acton_new_gc allocates no count kind"); \
                               $T $t = acton_new_gc(sizeof(struct $T), &$T ## G_methods, acton_actor_kind_); \
                               $ActorHeaderInit((B_Actor)$t); \
                               $ConstructionRegister((B_Actor)$t); \
                               $t; })

void $ActorHeaderInit(B_Actor actor);
void $ConstructionRegister(B_Actor actor);
void $InstallFinalizer(void *actor, GC_finalization_proc fn);
B_Actor $ConstructionBegin(void);
B_NoneType $ConstructionEnter(B_Actor actor);
B_NoneType $ConstructionEnd(B_Actor parent);
B_NoneType $ConstructionAbort(B_Actor parent, B_BaseException exception);
B_NoneType $ConstructionStartup(B_Actor actor);

// One worker owns a construction context until the outermost direct
// constructor returns. No actor in the context can run before it commits.
struct ConstructionActor {
    B_Actor actor;
    GC_finalization_proc finalizer;
    struct ConstructionActor *next;
};
// An object of the class kind, so that the collector does not scan
// baseline, microseconds since boot. Its class struct holds nothing but the
// descriptor and a name.
struct ConstructionContext {
    $SuperG_class $class;
    unsigned depth;
    time_t baseline;
    B_Msg messages;
    B_Msg startups;
    struct ConstructionActor *actors;
    B_BaseException failed;
};
#define ConstructionContextG_GCFIELDS(F, X)                                 \
    F(struct ConstructionContext, depth, X)                                 \
    F(struct ConstructionContext, baseline, X)                              \
    F(struct ConstructionContext, messages, X)                              \
    F(struct ConstructionContext, startups, X)                              \
    F(struct ConstructionContext, actors, X)                                \
    F(struct ConstructionContext, failed, X)
ACTON_GC_CHECK_FIELDS(struct ConstructionContext, ConstructionContextG_GCFIELDS, 1);
extern struct $SuperG_class ConstructionContextG_methods;

// Function form of $NEWACTOR for generated Zig code, which gives the kind
// of the collector for the actor's struct.
B_Actor $newactor(size_t size, $WORD methods, int kind);

#ifdef ACTON_THREADS
// A thread that is not a worker runs no continuation
#define GET_SELF() (thread_wctx ? thread_wctx->actor : NULL)
#define SET_SELF(a) thread_wctx->actor = a
#else
#define GET_SELF() self_actor
#define SET_SELF(a) self_actor = a
#endif
// GET_SELF for code that cannot expand the macro, such as Zig
B_Actor get_self(void);

// The body drops its frame on normal exits and reports return/break/continue
// through tag. A raised exception is popped here and returned to the caller.
B_BaseException $sync_try(int (*body)($WORD), $WORD ctx, int *tag);

$R $PUSH_C($Cont);
B_BaseException $POP_C();
void $DROP_C();
#define $PUSHF_C $PUSH_C
#define $RAISE_C $RAISE

struct WorkerCtx;
typedef struct WorkerCtx *WorkerCtx;
// A worker writes its context for every continuation, new message and actor,
// and whenever it enters or leaves a try block, so no two contexts share a
// cache line (see struct mpmcq).
struct WorkerCtx {
    int64_t id;
    uv_loop_t *uv_loop;
    volatile JumpBuf jump_top;
    // The actor whose continuation this worker is running, or NULL when it
    // runs none. It is not a thread-local of its own: macOS keeps the
    // thread-locals of each thread in a small heap block, and the blocks of
    // several threads can share a cache line.
    B_Actor actor;
    struct ConstructionContext *construction;
    // The next key this worker hands out, and the distance to the one after
    // it (see get_next_key())
    int64_t key_next;
    int64_t key_step;
    // When this worker next looks at the injection queue first (look_due),
    // the state of its random choice of a worker to steal from, and whose
    // local queue it looks at next to balance the load (lrq_balance)
    int64_t inject_due;
    uint32_t steal_seed;
    uint64_t balance_next;
    // The worker loop's exception frame, at the bottom of the frame stack.
    // The first continuation in a call of wt_work_cb() pushes it, with a
    // setjmp in that call, and a raise that no try catches longjmps to it.
    // It stays pushed after the call returns, until clear_before_poll()
    // drops it and zeroes it right before the loop polls, so it cannot live
    // on the stack.
    struct JumpBuf jump0;
} __attribute__((aligned(128)));
extern WorkerCtx wctxs[MAX_WTHREADS];
#ifdef ACTON_THREADS
// The context of the worker that runs on this thread, or NULL on a thread
// that is not a worker
extern _Thread_local WorkerCtx thread_wctx;
#endif

WorkerCtx get_wctx();
int get_wtid();

extern pid_t pid;

void wake_wt(int wtid);

time_t current_time();
bool next_timeout(time_t *due);
bool handle_timeout(time_t now);
void rts_shutdown();

void pin_actor_affinity();
void set_actor_affinity(int wthread_id);

//typedef B_int B_Env;

void B_Actor$serialize(B_Actor, B_NoneType);
void B_Actor$deserialize(B_Actor, B_NoneType);

bool B_MsgD___bool__(B_Msg self);
B_str B_MsgD___str__(B_Msg self);
B_str B_MsgD___repr__(B_Msg self);
void B_MsgD___serialize__(B_Msg self, $Serial$state state);
B_Msg B_MsgD___deserialize__(B_Msg res, $Serial$state state);


$ROW $serialize_rts();
void $deserialize_rts($ROW);


void $register_rts();
