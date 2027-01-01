# Zig in base

Base moves from C to Zig one piece at a time. For a piece that has moved,
the Zig file is the source. Its C header stays and is written by hand: the
rest of base and C extensions include it, and C code inlines what the
header defines, such as the box functions in `builtin/int.h`.

A Zig file shares three things with C:

- the structs that both read, which the Zig file mirrors as `extern struct`
  types with the same fields
- the functions and variables that C defines and the Zig file uses
- the functions and variables that the Zig file exports for C

Nothing checks these by itself: Zig reads its own mirror, C reads its
header, and a difference between the two gives a program that reads the
wrong memory. `base/c_checks.zig` makes the build check them.

## The shape of a type

A type of Acton is one Zig struct, which holds its fields and its methods. A
method has the name that it has in the Acton source, `__init__` or `append`,
and is `pub` with the C calling convention. Helpers of the type are
functions of the same struct, with names of their own. An extension of the
type by a protocol is a struct next to it, named as the compiler names it,
such as `ShowD_slice`: an `extern struct` with the fields of the witness, or
an `opaque` when the witness has none. Another Zig file imports the type and
calls what is `pub` of it, as in `Float.box(x)`.

```zig
// struct B_slice in slice.h
pub const Slice = extern struct {
    class: *Class,
    start: ?*i64,
    stop: ?*i64,
    step: ?*i64,

    pub const c_name = "struct B_slice";

    pub fn __init__(self: *Slice, start: ?*common.Int, stop: ?*common.Int, step: ?*common.Int) callconv(.c) ?*NoneType {
        ...
    }

    fn text(self: *Slice) callconv(.c) *Str {
        ...
    }
};

const ShowD_slice = opaque {
    pub const c_name = "struct B_ShowD_slice";

    pub fn __str__(_: ?*ShowD_slice, s: *Slice) callconv(.c) *Str {
        return s.text();
    }
};
```

The C names of all this, such as `B_sliceD___init__`, are only in the list
of what the file exports. A struct that more than one file uses is defined
in the file of its type, and the others import it: `common.zig` names the
types that most files need.

## The checks

`base/build.zig` compiles `c_checks.zig` to an object for the target that
it builds base for. `c_checks.zig` lists base's Zig files in `files` and
the headers that the checks include in `prelude`, and hands both to
`c_checker.zig`, which at compile time walks the files and writes C:

- for every tagged mirror, a `_Static_assert` on `offsetof` and the size of
  each field, and on `sizeof` of the struct, with the numbers that
  `@offsetOf` and `@sizeOf` give in Zig
- for every field of a mirror that is a pointer or a scalar, whether it is
  a pointer in C as well, as `ACTON_GC_IS_POINTER` in `rts/common.h` tells:
  Zig takes the descriptors and kinds of the collector from the mirrors
- for every function that the file imports or exports, a C prototype, which
  conflicts with the declaration in the header when a type differs
- for every variable that the file imports or exports, a check of its size
- for every constant in `c_values`, a check of its value

The text lies in a constant of the object, between two markers.
`c_checks_copy.zig`, a tool built for the host, copies it out to
`c_checks.c`, and base compiles that file with the C headers and the flags
of its other C files. LLVM compiles the object, as Zig's own x86_64 backend
can leave old copies of the text there, overwritten in part. A difference
stops the build, with a message that names the mirror and the field, or
the function and its Zig file. The checks cost some seconds for each
target, once; Zig caches the object.

The checks do not see:

- the type of a field beyond its size and whether it is a pointer: an
  `int64_t` that Zig reads as an `f64` passes
- declarations outside the headers that `c_checks.c` includes, such as
  those in the `.ext.c` files of std
- a Zig file that is not in `files`
- the `.ext.zig` of a project: only base's files and std's `.ext.zig` are
  checked

## Tags

A Zig file tells the checks what it shares with declarations next to the
code.

`c_name` names the C struct that a mirror is. A tuple of names says that
the mirror is the whole of each of them, as one Zig `Exception` stands for
`struct B_BaseException`, `struct B_ValueError` and `struct B_MemoryError`.
A pointer to the mirror becomes a pointer to the first name in a prototype.

```zig
pub const Row = extern struct {
    next: ?*Row,
    class_id: c_int,
    blob_size: c_int,

    pub const c_name = "struct $ROW";
};
```

`c_start` names a C struct that the mirror is the start of: the fields are
checked, and the C struct is at least as large as the mirror. A Zig file
uses it for the part of a struct that it reads, such as the first methods
of a class struct.

`c_fields` gives the C names of fields whose Zig names differ. A field
named `class` is `$class` in C without a rename. An empty name says that a
field, itself a struct, has no member of its own in C: its fields are
members of the C struct itself, as the fields of `struct $SuperG_class` are
in every class struct. Any other struct field is a C member, and its fields
are checked as `member.field`. A list of names for an array field names one
C member for each element: the closures of `function.zig` hold `refs`, an
array of words, which is `ref0` to `ref7` in C. An empty name in the list
leaves that member unchecked: the compiler numbers some members of a witness
struct, so their names change with the source.

```zig
pub const Class = extern struct {
    name: ?[*:0]const u8,
    descriptor: usize = 0,
    class_id: c_int = unassigned,
    superclass: ?*const Class = null,

    pub const c_name = "struct $SuperG_class";
    pub const c_fields = .{ .name = "$name", .descriptor = "$GCdescr", .class_id = "$class_id", .superclass = "$superclass" };
};
```

`c` is a namespace that holds what the file uses of C, by the C names:

```zig
pub const c = struct {
    pub extern var acton__allocator: Allocator;
    pub extern fn @"$RAISE"(e: *Exception) noreturn;
};
```

The file calls them as `c.acton__allocator` and `c.@"$RAISE"`. A C type
that the file only passes pointers to is an opaque with a C name:
`common.Opaque("struct B_float")`.

`c_exports` lists what the file exports, and `common.exportAll` exports
the list of the file that it is given:

```zig
pub const c_exports = .{
    .{ "B_sliceG_new", &Slice.new },
    .{ "B_sliceD_", Slice },
    .{ "B_ShowD_sliceD_", ShowD_slice },
};

comptime {
    common.exportAll(@This());
}
```

An entry with a pointer exports one symbol under its name. An entry with a
type exports the public declarations of the type, each under the name with
the declaration's name appended: its variables, and its functions with the C
calling convention. It leaves out types and the tags above, whose names start
with `c_`. An entry can also be another list, or a type that has a
`c_exports` of its own.

`exportAll` exports only in base's own compilation, whose root,
`base/__root.zig`, declares `acton_base`. Elsewhere it returns before it
reads the list, so a compilation that imports a file of base for its types,
as std's Zig does, neither exports base's symbols a second time nor holds,
in a Debug build, the functions and variables that the list names.

`c_values` lists C constants with their values in Zig:

```zig
pub const c_values = .{
    .{ "UNASSIGNED", Class.unassigned },
};
```

`c_include` is C that comes before the checks of the file, to include the
headers of a library that only this file uses:

```zig
pub const c_include =
    \\#define PCRE2_CODE_UNIT_WIDTH 8
    \\#define PCRE2_STATIC
    \\#include <pcre2.h>
;
```

`c_type` names the C type that an extern struct is when Zig does not
mirror its members: a type that is no C struct, as a complex double of C is
two doubles, or a struct whose members Zig does not name, as the compiler
numbers some members of a witness struct. Only the size and the alignment
are checked, and the struct stands for the type in prototypes:

```zig
pub const Value = extern struct {
    re: f64,
    im: f64,

    pub const c_type = "double _Complex";
};
```

`c_opaque` names the C struct that an extern struct is when the headers only
declare the C struct, without members. It is for the instance struct of a class
in an `.ext.zig` of std, of which the generated header has no more than that.
Nothing of the layout is checked.

The checks find mirrors among the public types of a file and in the types
of what it imports and exports. A struct or opaque in a prototype needs a
C name: without one the check stops with "has no c_name".

## Zig outside base: `.ext.zig`

A module of std or of a project can have its `NotImplemented` bodies in
Zig, in `<module>.ext.zig` next to `<module>.act`, in place of an
`.ext.c`. A module with both is refused. `std/src/math.ext.zig` is a small one.

An `.ext.zig` lists what it defines in `c_exports` and exports nothing
itself. The Zig of a library has one root, which exports the lists of all
its `.ext.zig` files with `common.exportList`: `builder/build.zig` makes
the root of a project from the `.ext.zig` files that the compiler names in
`-Dacton_modules`, and `std/build.zig` makes std's from the files under
`std/src`.

The generated Zig of the module imports the file itself, as `ext`, and does
not use `c_exports`. It finds what it needs by the names of the Acton
source: a function `f` is `pub fn f`, a method `m` of class `K` is a
function `m` of the struct `K`, and an extension of `K` by protocol `P` is
the struct `PD_K`. The struct of a class whose `__init__` is
`NotImplemented` is its instance struct, with the functions `__serialize__`
and `__deserialize__` too. `__ext_init__` is optional. The generated
function calls the one in the file through `rt.call`, which casts
references and stops the build when a scalar or the number of parameters
does not match the Acton declaration.

An instance struct in an `.ext.zig` starts with `class` and the attributes that
the class declares in Acton, if any, in the same order and with the same names
(or with the Acton names in `c_fields`), and may have more fields after them.
Generated Zig, also that of other modules, has a struct of its own for the
class with the declared attributes only, and makes objects of the size of the
one in the `.ext.zig`. The build stops:

- if the struct in the `.ext.zig` does not start with the declared attributes,
- if it has more fields but `__init__` is written in Acton, where the compiler
  lays out the objects,
- if a class subclasses a class with its struct in an `.ext.zig`, as the
  attributes of the subclass would have the place of the other fields,
- if `__init__` is `NotImplemented` in a module with an `.ext.c`: a class cannot
  have its struct in C.

A module of base has its `.ext.zig` in `base/src`, as a part of base's own
Zig: it imports the files of base by their paths and exports its own
`c_exports`, and `base/__root.zig` and `base/c_checks.zig` name it. The
generated Zig of the module calls it by the C names, as it calls C.

The file imports base's Zig as the module `acton_zig`
(`base/generated.zig`): `common`, `wbar`, `array` and `gc`, for their types
and for the functions of `common`, `wbar` and `gc`, which define no
variables. From `rt` it takes the boxes of the scalar types, as in
`rt.native.int.box(x)` and `rt.unbox(rt.native.int, v)`. The other files of
base in `acton_zig`, such as `idict`, are there for the tests of base, which
check the contents of their structs. It
calls everything else of base through externs in `c`, by the C names. A
call of a function of base by its Zig name would compile a private copy of
the function into the library, with copies of the variables it reads, such
as a methods table, and so a second class that the rest of the program
does not know.

`std/build.zig` checks std's `.ext.zig` files as `base/build.zig` checks
base's files: it makes a `c_checks.zig` that lists them and includes the
generated header of each module, from which `c_checker.zig` writes the C.
Their tags are the same as those of base's files.

## The structs in generated Zig

The Zig that the compiler generates for a class is one struct. It has the
fields of the attributes, and what belongs to the class:

```zig
const Parser = extern struct {
    class: *Class,
    cmd: ?*B.str,
    ...

    const Class = extern struct { ... };    // the struct of the methods table

    fn parse(self: ?*Parser, argv: ?*B.list) callconv(.c) ?*Args { ... }
    fn new(cmd: ?*B.str) callconv(.c) ?*Parser { ... }

    var methods: Class = std.mem.zeroes(Class);
};
```

An actor has `newact` as well. `Class`, `methods`, `new` and `newact` get an
underscore at the end in a class with an attribute of that name.

Other modules see the class through the declaration file of its module, which
has the same struct with links to the C symbols in place of the functions:
`argparse.Parser.new(cmd)` calls `stdQ_argparseQ_ParserG_new`. So modules are
still compiled apart from each other.

The types of `__builtin__` that are not written in Acton, such as `str`, `list`
and `slice`, have a struct there too. It holds links to the functions of base,
as in `B.list.append(xs, x)`, whether base has them in Zig or in C. Generated
Zig sees none of the fields of such an object but `class`, and `val` of a
scalar. `rt.zig` reads the others by the structs in `rt.native`, and gives its
results the types of the declaration file, which it imports as `acton_decls`.

## Types

A function's parameter and return types must be the C types of its
declaration:

| Zig | C |
| --- | --- |
| `void`, `anyopaque` | `void` |
| `bool` | `bool` |
| `f32`, `f64` | `float`, `double` |
| `c_int`, `c_long`, ... | `int`, `long`, ... |
| `usize`, `isize` | `size_t`, `ptrdiff_t` |
| `i8` to `i64`, `u8` to `u64` | `int8_t` to `int64_t`, `uint8_t` to `uint64_t` |
| an enum | its tag type |
| `*T`, `?*T` | `T *`, with `const` and `volatile` carried over |
| `[*:0]u8` | `char *` |
| `*const fn (...) callconv(.c) R` | `R (*)(...)` |
| a mirror | its first C name |
| a struct with `c_type` or `c_opaque` | that type |

`$WORD`, any Acton value or `NULL` for `None`, is `void *`, so Zig has it as
`?*anyopaque` (`common.Word`). A pointer to a struct that Zig does not read
is a pointer to an opaque with that struct's C name, not `anyopaque`, so
that the prototype matches.

A function that does not return has `noreturn` in Zig and keeps the return
type of its C declaration: `$RAISE` returns `B_value` in C. Only its
parameters are checked. A variadic function, such as `log_log`, ends its
parameters with `...` in both.

## Rules for Zig in base

A raise longjmps out of the Zig frames that called it, and Zig knows
nothing of that. No `defer` or `errdefer` may wait in a function that can
raise, since it would never run.

In an object with a class, the pointer fields come right after the class.
The collector names them by their number. `common.new` and
`common.cleared` check this at compile time.

`common.strPrint` makes the str of a message, from a format of `std.fmt`:
`{s}` prints a C string or a slice of bytes, `{f}` a str. `$FORMAT` does the
same for C extensions with a format of `printf`, and is the one variadic
function that base defines.

Objects come from the allocation functions of `builtin/common.zig`:
`alloc`, `elems`, `pointerFree`, `make`, `new` and `cleared`. They take the
memory from the runtime's allocator, in the collector kind that the type
needs, and raise `MemoryError` when there is none. The code that builds a
value with them also runs at compile time, where the value becomes a
constant of the program.

Every struct that C also reads is a tagged mirror, and every function that
C defines is declared in `c`.

A class struct that Zig defines holds the descriptor of its objects from
the start, `.descriptor = common.descriptor(T)` in its `Class`. The class
structs of the other types of base are in `described` in `registration.zig`,
which gives them theirs.

## Porting a piece

1. Look for branches and sessions that change the same files.
2. Write the Zig file next to the C file, and import it from the
   `comptime` block of `base/__root.zig`.
3. Mirror and tag each C struct that it reads, declare in `c` what it uses
   of C, and list in `c_exports` what C calls.
4. Keep the header, written by hand: the structs, the prototypes and the
   inline functions. Remove the C file from the C sources in
   `base/build.zig`.
5. Add the Zig file to `files` in `base/c_checks.zig`.
6. Build base for the native target and cross-compile it for
   `x86_64-linux-gnu` and `x86_64-windows-gnu`, and fix what the checks
   report.
7. Run the tests of the type and `make test`. For hot code, compare
   `test/perf` against main.
