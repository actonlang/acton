# Zig backend fixtures

`acton build` compiles every module with the Zig backend, and
`acton build --c-codegen` with the C backend.

Every program in `cases/` has its expected output in a `.stdout` file next to
it. The `Zig code generation` group of the compiler tests copies them into one
project and runs them twice: every module compiled with C, then every module
with Zig.

The programs run in the write barrier's checker mode (`ACTON_GC_CHECK=1`),
where a pointer store without its barrier makes a program exit with status
70. `field_barriers` stores into old objects, with a field assignment and
with an explicit `__init__` call, and exits with 70 when either store misses
its barrier.

`large_class` declares a class whose instance struct has more words than a
bitmap descriptor names, with pointers past them, and checks its objects
after collections.

`parity` also names variables and attributes after Zig's keywords and
types, and after what the generated Zig imports.

`vector_field` declares a class with a `FixedArray[8, float]` attribute
between scalar and pointer attributes. C holds it as a vector of eight
floats and Zig as an array with the same layout, and the program reads,
replaces and computes with it.

`optional_fields` declares classes with optional scalar fields, which it
stores inline. `optional_consumer` subclasses them in another module and
reads and writes the inherited fields. One of its functions has a parameter
with the name of the module it imports.

`override_types` has methods that take more, or return something narrower,
than the parent's, and a function and actor methods whose signatures do.
`override_consumer` calls and subclasses them from another module, which knows
the types of the parent and of the signature.

`iterators` loops over ranges, lists, dicts and numeric arrays, which
both backends specialize: a for-loop range lives in the frame and `next`
stores its result in a tagged local, with no `just` object, and the
iterator of a builtin collection lives in the frame.

`slices` gets, sets and deletes slices of lists, strings, bytes and
bytearrays. A builtin worker only reads its slice during the call, so both
backends keep the slice and its bounds on the stack.

`own_iterators` has iterators written in Acton, whose `__next__` returns
`just(x)`, `nothing()`, the result of another `next`, a local and the result
of a function.

`shadowed_names` assigns a local that has the name of its function.

`native_layout.ext.zig` has the instance struct of the class `Native`, its
constructor and its serialization, and puts a field of its own before the
attribute of the Acton source, so code that guesses the layout reads the wrong
field. `native_consumer` reaches the attribute through a function of
`native_layout` and `native_fields` reads and writes it directly. The three run
with Zig only.
