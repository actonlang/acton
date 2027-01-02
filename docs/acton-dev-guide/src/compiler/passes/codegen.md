# Codegen

The compiler has two code generators. `Acton.CodeGenZig` generates the Zig
that a build compiles. `Acton.CodeGen` generates C, which a build compiles
instead with `--c-codegen`, and the `.h` of the module, which C extensions
include in both cases. The C generator will go away. `Acton.CodeGenZig` uses
its environment and its analyses, such as those of loops, optional fields and
closures.

## Zig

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

A module has three files for Zig in `out/types`:

- `<module>.zig` has the definitions. Each class is one struct, which holds its
  fields, its methods, its methods table and its constructor.
- `<module>.h.zig` declares the names of the module's source for the Zig files
  of other modules, as the `.h` does for C.
- `<module>.native.c` includes the module's `.ext.c`, if it has one.

[Zig in base](../../runtime/zig.md) describes the runtime that the generated
code calls, and how an `.ext.zig` fits in. [Names in generated
code](../names.md) has the Zig names and the symbols.

## C

`Acton.CodeGen.generateCode` returns the text of the `.h`, the `.c` and the
`.closures.inc`, and `Acton.CodeGen.tagged` puts a tag line in front of each:

```c
/* Acton impl hash: ... */
```

`Acton.Compile` tags the `.c` and the `.closures.inc` with the module's codegen
tag (`codegenTag`): the module implementation hash combined with its imports,
for a DBP module its selected top-level names, its source path and, while
`#line` directives are emitted, its source hash. The label is therefore
historical: the tag covers everything the back passes read, not just the raw
module implementation hash. The `.h` is tagged with the hash of its own text
(`headerTag`), and the `.c` records that tag after its own, following the word
`header`. A build follows each tag with the stamp of the build of the compiler
that generates the code, so that the code of another build counts as out of
date (see [Incremental compilation](../incremental_compilation.md)).

The `.h` declares the top-level names of the module's source, which the modules
that import it use. The names that the compiler makes up are `Internal` names,
such as the closures, functions and continuations that lambda lifting moves to
the top level and the witness variables of top-level expressions. Their
declarations, made by the same code as the header's (`hDecls`), come right
after the `.c` includes its own `.h`, before the `.ext.c` (or the
declaration of the `__ext_init__` of an `.ext.zig`) and every
definition, and the `.closures.inc` shares them, since it is part of the same
translation unit. No other module and no hand-written C names them, so an edit
that adds, removes or changes a closure or a top-level witness changes the `.c`
but not the `.h`, and Zig reuses the objects of the modules that include the
`.h` and whose own code is the same. `--hgen` prints the `.h` and `--cgen` the
`.c` with these declarations.

File builds put generated closure implementations, global initialization chunks,
and method-table initialization in `<module>.closures.inc`, next to the module's
`.c` in `out/types`. The `.c` includes that fragment in the same translation
unit, after its ordinary definitions. This keeps declarations, external C
extensions, source line directives, and initialization dependencies intact.
`--cgen` shows a complete listing without an external fragment.
Incremental freshness checks include the fragment hash; deleted modules also
have their owned fragments pruned.

An expression `embed("path")` is generated as
`actBytesFromCStringLength((const char *)<array>, <size>)`, where the array is
declared `extern` at the top of the `.c` and defined in the module's data C
file, `<module>.embed.c`. `Acton.CodeGen.genEmbedData` returns the text of that
file, and `Acton.Compile` puts a tag line in front of it as for the other
files, with the tag `dataTag`. The name of the array is the module's C prefix,
`embed$` and the first 32 hexadecimal digits of the SHA-256 of the path. A file
without content has no array, and its expression is
`actBytesFromCStringLength("", 0)`. See
[Incremental Compilation](../incremental_compilation.md) for when the data C
file is written.

Generated closures have typed capture structs and a separate class identity
for each distinct body. A static `$ClosureLayout` describes their size,
method table, and capture fields using C `offsetof` and `sizeof`. Field
entries distinguish object references from raw scalar class IDs. Tiny typed
serializer and deserializer wrappers call shared runtime walkers that preserve
ordinary graph back-references and external actor references. Deserialization
registers newly allocated objects before restoring their captures, supports the
allocation-only phase, and can fill an already allocated object. Raw scalar
fields are copied at their actual width; padding is never serialized.

Within a module, closures with the same ordered capture representations share
one field array. Object reference types and capture names may differ; raw scalar
class IDs stay distinct even when their widths match. Generated C static
assertions verify each reused field's actual offset and size against the first
closure using that array. Each closure keeps its own layout, object size, method
table, and class identity. Empty closures need no field array.

Closure constructors allocate and assign captures directly. Their unused
`__init__` slot is null. For Proc closures, `__exec__` reuses `__call__` when the
actual C slot signatures match. Pure and Mut `__call__` and `__exec__` share
one adapter; boxed evaluation results are forwarded without unboxing and
allocating another box. Action has separate adapters: `__call__` waits for the
action result, whereas `__exec__` returns its message to the continuation.

Within a module, capture-independent adapters are pooled by their generated C
signature and body after canonicalizing parameter names and boxed pointers to
the RTS's existing `$WORD` representation. Arity, effect family, exact raw
scalar representations, and any remaining conversions stay part of the key.
Each helper dispatches through the primitive closure header; generated static
assertions verify the target method-table slot's offset and size. Adapter
helpers are private to the translation unit and have no per-class prototypes
in the header. Closure objects hold no pointer to their layout.

Scalar boxing also reuses an expression's existing box when its generated C
representation is boxed and its Acton type exactly matches the requested scalar
type. Identity lambda bodies therefore return their argument directly. Raw
computed values and numeric conversions retain the required boxing.

The shared walkers loop over a closure's field descriptors and read each
descriptor at run time. The same two walkers serve every closure.

## Numeric list storage

On a 64-bit target the compiler can pack a fresh literal with a known
`list[int]` or `list[float]` type. This includes an empty literal followed by
appends. A generic factory can produce a boxed list of exactly the same
Acton type. Both representations use a 32-byte header. Bits 61 and 62 of
the capacity carry the storage kind, above the maximum legal size. A
numeric buffer contains raw 64-bit values and is allocated pointer-free.

The representation stays fixed while a list is observable. Both generators
use checked numeric reads, appends and iterator steps that accept either
representation. For short loops over one stable numeric list parameter,
the C generator can select the representation once on entry. Only the
representation is invariant. Length and the backing pointer can change.

Generic operations box values on read and unpack them on write as needed.
Native code should use `B_list_at` and `B_list_capacity` in C, or `at` and
`room` in Zig. Direct pointer-slot access requires a known boxed list.
Serialisation writes the same stream of elements for both representations.
Restoring a list uses boxed storage.

## Integer keys in ordered dictionaries

The C and Zig generators use the key type of a resolved builtin call.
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
loop's iterator in the C function's automatic storage. For example:

```acton
def total(xs: list[int]) -> int:
    result = 0
    for value in xs:
        result += value
    return result
```

The generated C function declares a `struct B_IteratorD_list` and initializes
it with `B_list_base_iter_init`. Generated Zig uses `rt.ListIterator`. Both
read the current length and data on every step, so an alias can grow or
clear the list during the loop. A concrete numeric loop can receive the
next value directly as an integer or float.

The optimization has three requirements:

- Normalizer created the iterator variable privately for a `for` loop. User
  variables containing iterators are outside this optimization, even when
  they happen to be local to the function.
- CodeGen recognizes the builtin iterator factory, either as a direct call or
  through a compiler-created local witness whose builtin origin is known.
  Generic witness parameters and user-defined iteration use the ordinary path.
- The generated C function is synchronous. Functions returning the RTS
  continuation result (`$R`) keep heap iterators, since a continuation may use
  the iterator after the current C activation returns.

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
struct per eligible loop in the C frame; it does not grow with the number of
iterations. A source reference in that storage may conservatively remain live
until the function returns.

The native helpers share initialization logic with heap iterators and keep the
ordinary class pointer and source reference. The conservative GC scans C
stacks and registers, so temporary source collections remain reachable during
iteration. The inline steps follow the same mutation rules as `__next__`.
Iterator layouts and serialization methods are unchanged. This does not remove allocations made while producing elements,
such as tuples from dictionary items or boxed byte values.

This local proof does not depend on general escape analysis. Extending it to
named iterators or helper calls would require proving both that the iterator
cannot escape and that every use stays within the lifetime of the same C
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
