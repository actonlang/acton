# Codegen

`Acton.CodeGenZig` generates the Zig of a module, which the build compiles.
`Acton.CodeGen` has what it is built on: the environment, the layouts of
classes, the calling conventions and the analyses of loops, optional fields and
closures. It also generates the C that a build still needs, which is the header
for C extensions and the data of embedded files.

`Acton.CodeGenZig` turns the declarations of a module into declarations of a
Zig file, in the syntax of `Acton.ZigSyntax`, which prints the file. The
generator says what the code does. The printer decides what depends on the code
around a name, for which it looks at all statements that can see the name:

- whether a local variable is a `var` or a `const`, and whether a parameter
  that changes needs a copy,
- what becomes of a variable or a parameter that nothing uses,
- the names of what the compiler made up, whose identifiers have a `$`, and
  those of the modules that the file imports,
- where parentheses go.

`Acton.ZigGen` generates the fast versions of loops from the plans of
`Acton.LoopOpt`, in the same syntax.

## The files of a module

A module has these files in `out/types`:

- `<module>.zig` has the definitions. Each class is one struct, which holds its
  fields, its methods, its methods table and its constructor.
- `<module>.h.zig` declares the names of the module's source for the Zig files
  of other modules.
- `<module>.h` declares the same names for C extensions.
- `<module>.native.c`, only in a module with an `.ext.c`, includes it.
- `<module>.embed.c`, only in a module that embeds files, has their data.

`--zgen` prints the `.zig` and `--hgen` the `.h`.

[Zig in base](../../runtime/zig.md) describes the runtime that the generated
code calls, and how an `.ext.zig` fits in.

The first line of each file has a tag:

```zig
// Acton impl hash: ...
```

`Acton.Compile` tags the `.zig` with the module's codegen tag (`codegenTag`):
the module implementation hash combined with its imports, for a DBP module its
selected top-level names, and, for a module with `NotImplemented` bodies, its
source path. The label is therefore historical: the tag covers everything the
back passes read, not just the raw module implementation hash. The `.h.zig`,
the `.h` and the `.native.c` are tagged with the hash of their own text
(`textTag`), and the `.zig` records those tags after its own, following the
word `with`. A build follows each tag with the stamp of the build of the
compiler that generates the code, so that the code of another build counts as
out of date (see [Incremental compilation](../incremental_compilation.md)).

The `.h.zig` and the `.h` declare the top-level names of the module's source,
which the modules that import it use. The names that the compiler makes up are
`Internal` names, such as the closures, functions and continuations that lambda
lifting moves to the top level and the witness variables of top-level
expressions. Only the module's own `.zig` has them. So an edit that adds,
removes or changes a closure or a top-level witness changes the `.zig` alone,
and Zig reuses the objects of the modules that import the module and whose own
code is the same.

An expression `embed("path")` is generated as `rt.embedded(<array>)`, where the
array is declared `@extern` in the `.zig` and defined in the module's data C
file, `<module>.embed.c`. `Acton.CodeGen.genEmbedData` returns the text of that
file, and `Acton.Compile` puts a tag line in front of it as for the other
files, with the tag `dataTag`. The name of the array is the module's C prefix,
`embed$` and the first 32 hexadecimal digits of the SHA-256 of the path. A file
without content has no array, and its expression is `rt.embedded("")`. See
[Incremental Compilation](../incremental_compilation.md) for when the data C
file is written.

## Closures

Generated closures have typed capture structs and a separate class identity
for each distinct body. A static `rt.ClosureLayout` describes their size,
method table, and capture fields using `@offsetOf` and `@sizeOf`. Field
entries distinguish object references from raw scalar class IDs. Tiny typed
serializer and deserializer wrappers call shared runtime walkers that preserve
ordinary graph back-references and external actor references. Deserialization
registers newly allocated objects before restoring their captures, supports the
allocation-only phase, and can fill an already allocated object. Raw scalar
fields are copied at their actual width; padding is never serialized.

Within a module, closures with the same ordered capture representations share
one field array. Object reference types and capture names may differ; raw scalar
class IDs stay distinct even when their widths match. Checks at compile time
compare each reused field's actual offset and size with the first closure
using that array. Each closure keeps its own layout, object size, method
table, and class identity. Empty closures need no field array.

Closure constructors allocate and assign captures directly. Their unused
`__init__` slot is null. For Proc closures, `__exec__` reuses `__call__` when the
actual slot signatures match. Pure and Mut `__call__` and `__exec__` share
one adapter; boxed evaluation results are forwarded without unboxing and
allocating another box. Action has separate adapters: `__call__` waits for the
action result, whereas `__exec__` returns its message to the continuation.

Within a module, closures whose capture-independent adapters are the same
function share one (`shareClosureAdapters`). The adapters are compared after
giving their parameters the same names and their boxed pointers the RTS's
`rt.Word` representation. Arity, effect family, exact raw scalar
representations, and any remaining conversions make adapters differ. A shared
adapter dispatches through the primitive closure header. Closure objects hold
no pointer to their layout.

Scalar boxing also reuses an expression's existing box when its representation
is boxed and its Acton type exactly matches the requested scalar type. Identity
lambda bodies therefore return their argument directly. Raw computed values and
numeric conversions retain the required boxing.

The shared walkers loop over a closure's field descriptors and read each
descriptor at run time. The same two walkers serve every closure.

## Numeric list storage

On a 64-bit target the compiler can pack a fresh literal with a known
`list[int]` or `list[float]` type. This includes an empty literal followed by
appends. A generic factory can produce a boxed list of exactly the same
Acton type. Both representations use a 32-byte header. Bits 61 and 62 of
the capacity carry the storage kind, above the maximum legal size. A
numeric buffer contains raw 64-bit values and is allocated pointer-free.

The representation stays fixed while a list is observable. Length and the
backing pointer can change. Generated code uses checked numeric reads, appends
and iterator steps that accept either representation.

Generic operations box values on read and unpack them on write as needed.
Native code should use `B_list_at` and `B_list_capacity` in C, or `at` and
`room` in Zig. Direct pointer-slot access requires a known boxed list.
Serialisation writes the same stream of elements for both representations.
Restoring a list uses boxed storage.

## Integer keys in ordered dictionaries

The code generator uses the key type of a resolved builtin call.
For example, the compiler can pass `i` as a signed 64-bit integer here
even though the value type is unknown.

```acton
def lookup[V](d: dict[int,V], i: int) -> V:
    return d[i]
```

The same applies to membership, insertion, deletion, `get`, `pop`,
their variants with defaults, and `setdefault`. The runtime checks the
dictionary's stored `Hashable` witness. The builtin integer witness selects
compact storage. A different witness gets the boxed key and controls hashing
and equality. Code with an unknown key type still uses the boxed interface,
which can also read and update compact dictionaries.

An integer entry occupies 16 bytes on 64-bit targets. It holds a signed key
and a reference to the value. Only the value is traced. The hash is recomputed
when rebuilding the index or locating the last entry for `popitem()`. The
insertion order, deletion marker and probing scheme are shared with the
ordinary 24-byte entries. All integer keys are available, and `None` is a
valid value. Freezing boxes the keys in an independent `idict`. Serialisation
keeps the existing format and preserves holes so that iterators resume at
the correct position.

A private `for k in d` or `for k in d.keys()` loop can read an integer
directly. The iterator may live on the stack or on the heap. In particular,
an actor can keep the iterator across a suspension. Named iterators and
item pairs keep the boxed interface. Key and value iterators select the
entry layout when created or restored. The raw integer loop tests the
iterator's method table to distinguish compact and boxed keys. All paths
reload the current table on each step because the loop body can resize
the dictionary.

## Automatic storage for builtin loop iterators

For a direct `for` loop over a known builtin collection, CodeGen can place the
loop's iterator in a local variable of the function. For example:

```acton
def total(xs: list[int]) -> int:
    result = 0
    for value in xs:
        result += value
    return result
```

The generated function declares an `rt.ListIterator` and calls its `next`, with
no dispatch. It reads the current length and data on every step, so an alias can
grow or clear the list during the loop, and a concrete numeric loop receives the
next value directly as an integer or float. For another collection, as a dict,
it declares the iterator's struct, `rt.IteratorD_dict`, initializes it with
`rt.dictD_U_keys_init(&storage, xs)`, and uses the ordinary non-throwing
`__next__` method through a `B.Iterator` pointer. No iterator object is allocated
on the heap.

The optimization has three requirements:

- Normalizer created the iterator variable privately for a `for` loop. User
  variables containing iterators are outside this optimization, even when
  they happen to be local to the function.
- CodeGen recognizes the builtin iterator factory, either as a direct call or
  through a compiler-created local witness whose builtin origin is known.
  Generic witness parameters and user-defined iteration use the ordinary path.
- The generated function is synchronous. Functions returning the RTS
  continuation result (`rt.R`) keep heap iterators, since a continuation may use
  the iterator after the current activation returns.

The supported families are list/ilist, array, bitarray, bitset, dict/idict
(keys, values and items), set/iset, str, bytes and bytearray. An inline
`iter(...)` wrapper around a recognized factory is also eligible. Reverse
iteration and iterator combinators keep their existing construction behavior.
Range iteration has a separate, existing optimization.

Backing structs are declared at function scope. This is necessary because
normalization may initialize a loop iterator inside a conditional while
hoisting the iterator pointer outside that conditional. The storage therefore
outlives all uses of the pointer. A recursive call gets its own storage, and
repeated entry into a loop reinitializes its struct. This reserves one small
struct per eligible loop in the frame; it does not grow with the number of
iterations. A source reference in that storage may conservatively remain live
until the function returns.

The native helpers share initialization logic with heap iterators and keep the
ordinary class pointer and source reference. The conservative GC scans
stacks and registers, so temporary source collections remain reachable during
iteration. The inline steps follow the same mutation rules as `__next__`.
Iterator layouts and serialization methods are unchanged. This does not remove allocations made while producing elements,
such as tuples from dictionary items or boxed byte values.

This local proof does not depend on general escape analysis. Extending it to
named iterators or helper calls would require proving both that the iterator
cannot escape and that every use stays within the lifetime of the same
activation; a no-capture parameter summary alone is insufficient.

### Verification and motivating measurement

The compiler fixtures `stack_iterators.act` and
`stack_iterators_fallback.act` check recognized families and fallback paths.
The native regression `test/regression_auto/stack_iterators.act` runs in both
debug and fast modes and covers nesting, empty loops, mutation, early exits,
exceptions, recursion, forced GC with a temporary source, and suspension.

For the motivating `~/acton-local/bench/nbody.act`, matched builds from main
`14e0fe60` and this change used `--fast --always-build` and ran with
`--rts-wthreads 1`. The source SHA-256 was
`8a6375f660ed80b7e67a8a63559f9c5c873b94968ad4c39a102306700b0510c3`.
The RTS reported cumulative heap allocation, including startup:

| Iterations | Main | Automatic loop iterators |
| ---: | ---: | ---: |
| 0 | 269,040 bytes | 269,040 bytes |
| 1,000 | 432,736 bytes | 285,424 bytes |
| 5,000,000 | 480,332,416 bytes | 285,424 bytes |

Both builds printed identical energies for all three counts. At five million
iterations these were `-0.169075164` initially and `-0.169083134` finally.
The two list iterators in the advance loop previously accounted for 96 bytes
per iteration. The revised build has no iteration-dependent allocation in
that loop. These figures measure allocation volume, not peak resident memory;
small startup totals can vary between runs.
