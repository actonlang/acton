# Memory and GC

Acton processes contain two heaps with fundamentally different rules:

- **The GC heap**, managed by Boehm GC (`libgc`). Collection is conservative:
  the collector scans the GC heap, all thread stacks and registers, the data
  segment, and `GC_malloc_uncollectable` blocks for anything that looks like a
  pointer into the GC heap. `ALL_INTERIOR_POINTERS` is enabled, so a pointer
  into the middle of an object keeps the whole object alive. Conservatism cuts
  both ways where the collector scans every word, as in stacks, registers and
  objects of the normal kind: an integer there that holds a cast pointer value
  pins the object it points to, even though the type system thinks it is an
  integer. An integer field of an object of the class kind, every actor among
  them, of a count kind or of the pointer-free kind keeps nothing alive (see
  below).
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
stored first: `make` in `base/builtin/common.zig` for every kind, `unfilled`
and `tuple3` in `base/builtin/str.zig`, `new_bytes` in `base/acton.zig` and
`tuple2` in `base/builtin/int.zig` as for `GC_I_NORMAL`, and `box` and
`complex` in `base/builtin/int.zig` as for `GC_I_PTRFREE`.
The containers written in Zig make their objects with `newIn` and `cleared`
of `base/builtin/common.zig`. These refuse to compile for a struct that has a
scalar before a pointer, so that the pointers of an object are always the
words right after its class.
An object of a class, actor or closure that the code generator declares a
struct for is allocated in the kind that the field list of the struct gives,
`<C>G_GCKIND` (below): by its constructor, `$NEWACTOR`, its deserializer and
`$closure_deserialize`, which reads the kind from the layout of the closure,
and by the C functions that make such objects, `RAISE` for an exception and
the generated constructors, such as `stdQ_xmlQ_NodeG_new`. `$NEW` and
`$DNEW` allocate an object of a builtin class in the kind that its field
list gives, and so does the C code that allocates an `Actor`, a bigint, an
array, a bitarray or a bitset. Zig code allocates an object in the kind of
its struct, which `kindOf` in `base/builtin/common.zig` computes by the
rule below, as for a field list of the same layout, or in a kind that it
names at the site. It allocates ilists, idicts, isets, their iterators and
the iterators of dicts and sets that deserialize makes in the kinds of their
structs. So the ilists, idicts and isets that it allocates, the iterators
of these and of bytearrays, arrays, bitarrays and bitsets, the iterators of
lists, dicts and sets that deserialize makes, and the lists, dicts,
bytearrays and iterators that `$NEW` and `$DNEW` make are of a count kind
or the class kind, as the rule below gives. The classes of one word, such as
`NoneType`, `$Cont` and `$Serializable`, and the ranges that `$DNEW` makes
are of the pointer-free kind, which is not cleared. The
struct that holds the root and the tail of a tree, `struct B_ilist_tree`,
which is not an object of a class, and the nodes of an ilist, idict or
iset are of the normal kind. The objects that hold the changes of an idict
or iset and the entries that they have beside their tables are in the
count kinds of their structs (`base/builtin/hash_tree.zig`). The C code of
base allocates the other builtin objects that it makes by hand, in the
kind that it names at each site, whatever their field lists give. Messages
and the RTS's construction contexts are of the class kind,
`ACTON_GC_CLASS_KIND`, and the boxed scalars of `toB_int` and its
siblings, `complex` and `range` are pointer-free, `GC_I_PTRFREE`, as their
constructors write every field.
`str.c` allocates the values of strings and bytes in the kinds of their
forms (`str_describe`), and their iterators in the class kind. The field
lists of `struct B_str` and `struct B_bytes` do not show those forms, but
they give the class kind, whose descriptors mark every form, and `str.c`
checks that they do. The tuples, the payloads of the shared closures, and
the lists and flatdicts, their iterators and the bytearrays that base makes
by hand, such as a list display or `iter()` of a list, are of the normal
kind, `GC_I_NORMAL`. Zig code names the normal kind for the dicts and sets
that it makes, such as a display, the union of two sets or a dict or set
that deserialize makes, and for the iterators that `iter()` of a dict or a
set and `keys()`, `values()` and `items()` of a dict give
(`base/builtin/dict.zig`, `base/builtin/set.zig`). It names the class kind
for the tables of dicts, idicts, sets and isets, which have descriptors of
their own (`base/builtin/hash_table.zig`, `base/builtin/slot_table.zig`).
Every class struct holds a word for a GC descriptor of its instances at
byte 8 (`$GCdescr`, see `base/builtin/class_hierarchy.h`).

The class kind is kind 4, which the RTS makes right after `GC_INIT`, and
which has thread-local free lists (`thread_freelists_kinds` in
`base/build.zig`). The collector scans an object of it by the descriptor
that its first word leads to, so the integer fields of a message, such as
`$baseline`, microseconds since boot, keep nothing alive and the checker
does not read them. `acton_new` and `acton_new_gc` store `$class` behind a
compiler barrier: the collector scans nothing in an object whose first
word is still NULL.
The count kinds are kinds 5 to 11, which the RTS makes right after the
class kind, and which have thread-local free lists too. Kind 4 + p has the
bitmap descriptor that names words 1 to p. The collector scans an object
of a count kind by the descriptor of the kind, without the load of its
class that the class kind takes for every object it marks. `acton_new`
allocates count kind 4 + p, for p from 1 to 7, with `acton_malloc_count1`
to `acton_malloc_count7`, and so does `make` in `base/builtin/common.zig`.
They take the memory from the collector's `GC_malloc_client_kind1` to
`GC_malloc_client_kind7`, which allocate the seven kinds after the client
kind that the collector is built for, each with its kind as a constant, as
`GC_malloc_client_kind` allocates the client kind, the class kind, for
`acton_malloc_class`. Where the kind is not a constant after inlining, in
`$closure_deserialize` and in C compiled without optimization, as the
generated code of a Debug build, `acton_new` takes `acton_malloc_count`,
which passes the kind on to `GC_malloc_kind`. `acton_new_gc` allocates
none: `$NEWACTOR` checks that an actor is not of one.
An object allocated by its field list gets the kind that the list gives
(`ACTON_GC_KIND` in `base/rts/common.h`), and an object that Zig code
allocates by its struct gets the kind that `kindOf` in
`base/builtin/common.zig` gives by the same rule:

- with no pointer, the pointer-free kind;
- if every word after `$class` is a pointer, the normal kind;
- if its pointers are exactly words 1 to p, for p from 1 to 7, with
  scalars after them, count kind 4 + p;
- with any other layout, where a pointer comes after a scalar or more than
  seven pointers come before one, the class kind.

So every actor is of the class kind: the actor header holds integers
between its pointers. A Zig struct without a class, such as a node of a
tree, is of the normal kind if it holds a pointer, as the count kinds do
not scan word 0. The normal, the pointer-free and the count kinds do not
read the descriptor of the class.

Every instance struct has a field list, a macro `<C>G_GCFIELDS` that names
the members after `$class`, in the struct that declares each of them:
the list of a subclass starts with the list of its parent. In a struct that
the code generator declares, a class puts its own attributes after those of
its parent, first the pointers, then the optional scalars and then the
other scalars (`memberProps` in `CodeGen.hs`). So the pointers of an object
are the words after `$class` unless a parent holds a scalar. The code
generator emits the list of every class, actor, closure and continuation
that it declares a struct for, next to the struct, together with
`<C>G_GCKIND`, the kind that the list gives: pointer-free without a pointer
member, normal if every word after `$class` is a pointer member, count
kind 4 + p if its pointer members are exactly words 1 to p, p up to 7, else
the class kind. The objects of the class are allocated in that kind. An
object of the pointer-free kind is not cleared: its constructor sets the
presence words of its optional scalars and its `__init__` writes every
attribute, and its deserializer sets the presence words before either of
its two phases returns. The module's .c checks each list with
`ACTON_GC_CHECK_FIELDS` at compile time: every member is a pointer or a
scalar, and every word of the struct lies in a member, in chunks of 64
words, so structs of any size are checked. A member counts as a pointer if
its C type is a pointer type, also an atomic one. A vector of numbers, as
the `acton_vec8` that holds a `FixedArray[8, float]`, counts as a scalar,
and the check counts eight words for it. A member of an array,
struct or union type stops the build, and so does a word of the struct that
holds only alignment padding. The structs written in C have their
lists next to them (`B_MsgG_GCFIELDS` next to `struct B_Msg` in
`base/rts/rts.h`, `B_strG_GCFIELDS` in `base/builtin/str.h`). The code
generator declares no instance struct for a class whose `__init__` is
`NotImplemented`, or whose body is `NotImplemented` and whose `__init__`
is abstract, as for `Msg` and `cptr`: C code writes the struct and its
list, base for the classes of `__builtin__` and the module's C extension
for any other class (the guide's chapter on integrating a C library says
how). A class whose `__init__` is abstract has no constructor, and C code
makes its objects with `acton_new`. The header of the module defines
`<C>G_GCKIND` of a class written in C outside `__builtin__` from the list
in the C extension, so that the generated constructor and deserializer of
the class allocate its objects in that kind, and C code that makes them
passes that kind to `acton_new`: in the pointer-free kind its C `__init__`
or that C code writes every member. The module's .c
checks these lists too, after the C extension, in as many chunks as the
attributes that the class declares in Acton need, at least one. If the C
code defines no list, an `#error` there stops the build with a message
that names the macro to define. After all its checks, the .c defines each
missing list as empty, so that the module initialization adds no error of
its own. At start-up
`ACTON_GC_DESCRIBE` sets `$GCdescr` of every class struct from its list,
before the first object of the class is allocated from the collector: the
module initialization for the classes that the code generator initializes,
`$register_rts` for the static class structs of the RTS, and the C
extension of a module for a class struct that it defines, as `logging` does
for its witness. `$register_builtin` (`builtin/registration.zig`) sets the
descriptors of the C class structs of `base/builtin` from Zig mirrors of
their instance structs, and a class struct that Zig defines holds its
descriptor from the start. If every pointer
member lies in the first 62 words, the descriptor is a constant that the
compiler computes from the list: the bitmap descriptor that
`GC_make_descriptor` makes. For a larger object `GC_make_descriptor` makes
it at start-up. A class without a pointer member gets a bitmap descriptor
that names no word, so no described class holds 0.

Only the C extension declares a struct written in C, so the objects of
such a class can be used only in its module: another module sees an
incomplete type. Outside `__builtin__`, a class written in C cannot be
subclassed, in its module or another, and it can only subclass classes
whose objects hold no attributes, so that its struct never has to follow
the layout of another struct. The .c of the module stops the build with an
`#error` for a class that subclasses a class written in C of the module,
and with a static assertion for a class written in C if the struct of one
of its ancestors other than `object` and `value` is larger than the struct
of `object`. The header of a module defines the list of every class that
the code generator declares a struct for, and only the C extension defines
a list written in C, so the .c of a module finds the classes written in C
of other modules by their missing lists: it guards the list of each
ancestor from another module as it guards the list of a class written in
C, with an `#error` that states the rule. Base defines the lists of the
classes of `__builtin__` and `$` in its headers, so their subclasses need
no guard, the actors of every module among them, which subclass `Actor`. A
class gets one message at most, and its checks only without one.

A struct written in C holds no member for an attribute that its class
inherits. The code generator writes `__get_attr__`, `__serialize__`,
`__deserialize__` and the initialization of the optional attributes of such
a class over the attributes that it declares itself. A C extension that
defines `<C>G_CUSTOM_SERIALIZATION` writes `__serialize__` and
`__deserialize__` of its class itself, as the C extension of
`std.fixedarray` does for `FixedArray`. The Acton code of its module reads
and writes an inherited one in the struct of the nearest ancestor that
holds it and whose struct is complete in the module: a generated class,
whose struct holds every attribute that the class has, or a class written
in C of the module that declares the attribute. Only its list shows whether
an ancestor of another module is generated, so where such an ancestor comes
first, the .c defines a macro that names the first one whose list is
defined. A generated class holds the optional attributes that it inherits
from a class written in C in its own struct, and the header of its module
redefines the macros that read and write them over that struct, so that
every module that includes the header reads and writes them there. The
header cannot tell which ancestor of another module is written in C, so it
puts these redefinitions under `#ifndef` of the ancestor's list. The header
of a generated ancestor defines its list and comes first, so the C compiler
skips them in programs that keep the rules. So, with the objects of each
class written in C used only in its module, a class that breaks a rule gets
its message and no other error, unless Acton code reads or writes an
attribute that a class written in C inherits, directly or only through
classes written in C, from the class written in C of another module that
declares it: no struct that holds the attribute is complete there, and the
C compiler adds errors about the incomplete struct after the message.

The descriptor names the words of pointer type only, and the collector
scans no other word of an object of the class kind or a count kind and no
word of an object of the pointer-free kind. An integer field keeps nothing
alive, so a C extension keeps a pointer to GC memory in a member of pointer
type, such as a `cptr` or `?cptr` attribute, never in an integer field. The
C extensions of base and std keep theirs in such attributes.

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
variables or spilled values for the barrier. Zig code has the barrier in
`base/rts/wbar.zig`.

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
