# Memory and GC

Acton processes contain two heaps with fundamentally different rules:

- **The GC heap**, managed by Boehm GC (`libgc`). Collection is conservative:
  the collector scans the GC heap, all thread stacks and registers, the data
  segment, and `GC_malloc_uncollectable` blocks for anything that looks like a
  pointer into the GC heap. `ALL_INTERIOR_POINTERS` is enabled, so a pointer
  into the middle of an object keeps the whole object alive. Conservatism cuts
  both ways: an `int64_t` actor field holding a cast pointer value pins the
  object it points to, even though the type system thinks it is an integer.
  Objects allocated pointer-free (`acton_malloc_atomic`) are not scanned at
  all: boxed scalars (`int`, `float`, `complex`, the fixed-width integers),
  ranges, slice bounds, bigint digits and string and byte data. A pointer
  stored as the value of a boxed `int` does not keep its object alive.
- **The libc heap**, managed by `malloc`/`free`. The collector never scans
  libc memory. A GC-heap object whose only reference is stored inside a
  libc-heap allocation is unreachable as far as the collector is concerned and
  will be collected while still in use.

That second bullet is the single most important rule when working on the
runtime or on `.ext.c` modules: **a GC pointer stored in libc memory does not
keep its referent alive.**

## The Acton allocator

Acton objects (actors, builtin values, everything the compiler generates
allocations for) go through the `acton__allocator` function table
(`base/rts/common.c`), reached via `acton_malloc`/`acton_calloc`/etc. `main()`
re-points the table during startup (`base/rts/rts.c`):

1. After `GC_INIT()`, the table points at the GC (`GC_malloc`,
   `GC_malloc_atomic`, ... with `acton_noop_free`).
2. During module constant initialization it briefly points at libc, so that
   module-level constants live outside the GC heap.
3. Before the worker loops start it points back at the GC for the lifetime of
   the process.

`free` is deliberately a no-op in the GC regime: the collector reclaims
memory, and explicit frees of GC memory would be double-management.

An object of a class starts with `$class`, a pointer to the class
struct. Such an object is allocated with `acton_new(size, methods, kind)`
(`base/rts/common.h`), which stores `$class` before the caller stores
any field. The generated constructors, closures and deserializers, `$NEW`,
`$DNEW`, `$NEWTUPLE`, the builtins and the C extensions allocate through
it. Actors (`$NEWACTOR`), the messages that `B_MsgG_new` makes, the RTS's
construction contexts (`$ConstructionBegin`) and `$CONSTCONT` continuations
come from `acton_new_gc`, which allocates in the same way, but straight from
the collector. The RTS and the generated code never run `$NEWACTOR`,
`B_MsgG_new`, `$ConstructionBegin` or `$CONSTCONT` while modules initialize,
as the comment of `acton_new_gc` explains, and a C extension that runs
`B_MsgG_new` or `$CONSTCONT` from a def relies on that def not running then.
The deserializers of `B_Msg` and `B_Actor` allocate with `acton_new`, since
the builtin `deserialize()`, which the top level of a module can call, runs
them.
Zig code, which cannot call `acton_new`, allocates as it does, with `$class`
stored first: `unfilled` and `tuple3` in `base/builtin/str.zig`, `new_bytes`
in `base/acton.zig` and `tuple2` in `base/builtin/int.zig` as for
`GC_I_NORMAL`, and `box` and `complex` in `base/builtin/int.zig` as for
`GC_I_PTRFREE`.
The kind is `GC_I_PTRFREE` where the object holds no pointer besides
`$class` and its constructor writes every field (the boxed scalars of
`toB_int` and its siblings, `complex`, `range`), `ACTON_GC_CLASS_KIND` for
messages and the RTS's construction contexts, and `GC_I_NORMAL` for
everything else. Every class struct holds a word for a GC descriptor of its
instances at byte 8 (`$GCdescr`, see `base/builtin/class_hierarchy.h`).

The class kind is kind 4, which the RTS makes right after `GC_INIT`, and
which has thread-local free lists (`thread_freelists_kinds` in
`base/build.zig`). The collector scans an object of it by the descriptor
that its first word leads to, so the integer fields of a message, such as
`$baseline`, microseconds since boot, keep nothing alive and the checker
does not read them. `acton_new` and `acton_new_gc` store `$class` behind a
compiler barrier: the collector scans nothing in an object whose first
word is still NULL. A
class of the kind lists its members in a field list (`B_MsgG_GCFIELDS` next
to `struct B_Msg` in `base/rts/rts.h`), from which `ACTON_GC_CHECK_FIELDS`
checks at compile time that every word is covered and `ACTON_GC_DESCRIBE`
makes the descriptor in `$register_rts`, before the first message is
allocated. A member counts as a pointer if its C type is a pointer type, so
a pointer to GC memory must never be kept in an integer field of such an
object. A member of an array, struct or union type or of an atomic pointer
type stops the build, and so does a word of the struct that holds only
alignment padding. In every other class `$GCdescr` is 0.

## Write barrier

Every build compiles the collector with its manual dirty-bit mode only and
the program with a write barrier (`base/rts/wbar.h`). The collector refuses
the manual mode without threads, so targets without threads (wasm) cannot be
built. In generational mode (`ACTON_GC_MODE=generational`) the collector reads
those bits:

- a minor collection rescans the marked objects of the dirty blocks, pushes
  the roots and marks to the end;
- a collection marked in slices reads the bits at its first stop (minor) or
  clears them (full), marks in world-stopped parallel steps, and at its final
  stop rescans the marked objects of the blocks dirtied since the first,
  pushes the roots and marks to the end. Steps push no roots and scan no
  stacks.

The collector marks only with every thread stopped, and reads and clears the
bits only with every thread stopped. So the barrier needs no memory fence.

**The invariant.** At every read of the bits, every marked object that holds
a pointer to an unmarked object lies in a dirty block, or in a block of a kind
that every read rescans (uncollectable objects, `acton_malloc_rescanned`).

**The barrier.** After `*slot = v` in object `obj`: set the bit of the slot's
block, with an atomic OR only if it is clear, and keep `v` in a register until
then. A thread stopped between the store and the bit has `v` in a register,
so that stop marks it, and the bit set after the restart serves the next
read. `ACTON_STORE_ATTR` (generated code) and `ACTON_STORE` evaluate the
value first, then the receiver, as clang does for the plain assignment.

**Ordinary mode.** The collector reads the bits only in its incremental mode,
which `GC_INIT` chooses. Nothing calls `GC_enable_incremental` afterwards, and
the manual dirty-bit mode never leaves incremental mode, so the mode holds for
the whole run. `acton_init_write_barrier` (`base/rts/common.c`), right after
`GC_INIT`, gives the barrier the collector's table (`acton_gc_dirty_bits`) in
incremental mode only. In ordinary mode the pointer stays NULL: every barrier
tests it and sets no bit, and `ACTON_WBAR_RANGE` returns at once. The hint on
the test follows the default mode of the build (the `gc_mode` build option,
`ACTON_GC_MODE_GENERATIONAL` in `acton_gc_config.h`), so the barrier's work is
out of line unless generational mode is the default. `ACTON_STORE_ELEM` stores
an element of a pointer array, such as the data of a list, with the barrier,
and evaluates the value first like `ACTON_STORE`. In ordinary mode it is the
test and the plain store, so that loops of element stores keep no induction
variables or spilled values for the barrier.

**Rule F: stores that need no barrier.** A store into an object that the
storing code has held in a local variable continuously since the object was
allocated. The collector makes this true:

- the allocator returns an unmarked object, or one in a block that is dirty
  for the next read (the blocks of thread-local free lists, whose entries a
  collection marks, are dirtied at every root push; so is the block of a
  marked object that `GC_free` releases);
- every stop that pushes roots dirties, for the next read, the block of every
  object a stack or register references, and every block of a large one;
- while a collection is in progress, every block the allocator hands out is
  dirty for its final read.

Rule F covers `__init__` and `G_init` stores into `self` of classes (not
actors, not static methods), closure and continuation constructors, and C
constructors. It does not cover an object reached through the held one
(`B_listD_new(n)->data`), an object loaded back from the heap (the `--db`
restore fills objects allocated in an earlier pass, so every deserializer fill
has a barrier), or the result of realloc. So an explicit `C.__init__(x)` or
`C.G_init(x)` call first sets the bits of the blocks of `x` that struct `C`
spans (`acton_wbar_object`), unless `x` is the `self` of the calling
`__init__` or `G_init`. That object is still held by its constructor, or the
call that ran the calling method has covered it, since the struct of a class
begins with the fields of its parent class. Such calls run in functions and
methods that initialize an object again, and in the continuation of a `proc`
`__init__`, which loads `self` back from the heap. A barrier after the call
would be too late: the method does not keep the values it stores live.

**Moves and bulk copies.** `ACTON_WBAR_RANGE` over the destination, before
the first move: a step can scan a large object in pieces between two moves,
and the values in flight are only in registers or a temporary buffer. A
barrier after the copy is not enough for sliced marking. Values held on the
stack do not make a store safe either, since steps do not scan stacks.

**C libraries.** libuv writes pointers into the uv loops, handles and
requests and into memory it allocates with `realloc(NULL, n)`: in generational
mode those come from the rescanned kind (`acton_malloc_rescanned`,
`base/rts/common.c`). libuv's other allocations are uncollectable, which every
read rescans. The worker context, which `SET_SELF` writes for every
continuation, is rescanned too. Each allocation from the kind takes the
collector's allocator lock, so ordinary mode, which never reads the dirty
bits, allocates ordinary GC memory instead.

**Checking.** `ACTON_GC_CHECK=1` (`acton test --gc-check`) runs the
collector's checker at every read: it reports a marked object in a clean block
that points to an unmarked object, and exits with status 70. It reads the
words that the collector scans, in an object of the class kind only the
pointer words of its descriptor. It finds a
missing barrier only when nothing else dirtied the same block in that run, so
it needs many collections (small budget, 1 ms steps) and many runs.

## Finalizers

Actors that override `__cleanup__` get a GC finalizer: code generation emits a
guarded `$InstallFinalizer` (a thin wrapper around `GC_register_finalizer`,
`base/rts/rts.h`) in the actor constructor. Declaring `__cleanup__` as an
`action` means the finalizer merely enqueues a message; the cleanup body then
runs on the actor's affinity-pinned worker thread like any other message. The
message resurrects the actor for the duration of the cleanup; Boehm finalizers
are one-shot, so after the cleanup message has been processed and the last
reference dropped, the actor is collected without the finalizer running again.

A finalizer runs on whichever thread allocates once the collector has found
objects to finalize. Inside a continuation, the cleanup message joins the
outgoing queue of the running actor and is sent with that actor's other
messages. Anywhere else, including the worker loop between continuations, it
is sent at once.

Any stack word that points to an unreachable actor keeps it alive. A worker
with nothing to run waits in libuv's poll, whose frame holds an array of 1024
events that the kernel fills only partly, and that frame reuses the stack
where the worker ran continuations. Right before each poll, the worker zeroes
that part of its stack (`clear_before_poll`, `base/rts/rts.c`), so that the
pointers its earlier calls left there do not keep actors alive, and their
`__cleanup__` from running, for as long as the worker waits. It also drops and
zeroes the exception frame of the worker loop (`jump0` in the worker context),
whose setjmp saved registers that can point to a continuation that the worker
ran. The collector scans the registers of a waiting thread as well. On Linux
the kernel saves them, the vector registers included, in the signal frame that
stops the thread. In an optimized build a caller-saved register can still point
into a message that the worker handled, so `clear_before_poll` zeroes all the
caller-saved registers, the vector registers included, when it returns.

## IO and native libraries

The native IO stack (libuv, tlsuv, mbedtls and the native objects owned by
`.ext.c` modules) spans the boundary between the two heaps, and getting object
lifetimes right across that boundary has its own design, hazard catalogue and
ownership patterns. See [IO memory management](io_memory.md).
