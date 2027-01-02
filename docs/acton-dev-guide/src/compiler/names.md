# Names in generated code

A name of an Acton module has two forms in a compiled program:

- its Zig name, such as `Args.get_bool` in the Zig file of `std.argparse`.
  Zig has modules and structs of its own, so the name is nearly that of the
  Acton source.
- its symbol, such as `stdQ_argparseQ_ArgsD_get_bool`. Modules are compiled
  apart from each other, and the linker joins them by symbols. A symbol is
  one C identifier that holds the module, the class and the name.

The generated Zig exports each definition by its symbol:

```zig
comptime { @export(&Args.get_bool, .{ .name = "stdQ_argparseQ_ArgsD_get_bool" }); }
```

The declaration file of the module, `argparse.h.zig`, links to the symbol, so
another module writes `argparse.Args.get_bool`. C has only the symbols: the
generated `.h`, an `.ext.c` and the code of `--c-codegen` use them as names.

## From Acton to Zig and to the symbol

The module's name starts with the name of its project, which for the standard
library is `std`: `src/net/shapes.act` in the project `demo` is the module
`demo.net.shapes`, and its symbols start with `demoQ_netQ_shapesQ_`. A module of
base, such as `testing`, and a file that is compiled on its own, outside a
project, have no project's name in front.

The Zig names here are those in the module's own file.

| Acton | Zig | Symbol |
| --- | --- | --- |
| function `decode` of `std.aon` | `decode` | `stdQ_aonQ_decode` |
| method `get_bool` of class `Args` | `Args.get_bool` | `stdQ_argparseQ_ArgsD_get_bool` |
| `__init__` of class `Args` | `Args.__init__` | `stdQ_argparseQ_ArgsD___init__` |
| call of the class, `Args()` | `Args.new` | `stdQ_argparseQ_ArgsG_new` |
| methods table of `Args` | `Args.methods` | `stdQ_argparseQ_ArgsG_methods` |
| call of an actor, `Client(...)` | `Client.newact` | `stdQ_httpQ_ClientG_newact` |
| method `close` of actor `Client`, which sends a message | `Client.close` | `stdQ_httpQ_ClientD_close` |
| what that message runs in the actor | `Client.closeG_local` | `stdQ_httpQ_ClientD_closeG_local` |
| `__str__` in `extension AonParseError(Show)` | `ShowD_AonParseError.__str__` | `stdQ_aonQ_ShowD_AonParseErrorD___str__` |
| call of the builtin class `ValueError` | `ValueError.new` | `B_ValueErrorG_new` |

Other modules reach a builtin through `B`, as in `B.ValueError.new`, and the
functions of the runtime through `rt`: `rt.RAISE` is `$RAISE` in C.

## How a symbol is built

A symbol is built from names with marks. A mark is a capital letter and `_`,
and the letter says what the mark does. Two marks combine two names into one:

| Mark | Stands for | Meaning |
| --- | --- | --- |
| `Q_` | qualified | `aQ_b` is `b` in the module `a`, or the module `a.b` |
| `D_` | derived | `aD_b` is a name made of `a` and `b`: the method `b` of class `a`, or the extension of class `b` with protocol `a` |

The other marks start a name:

| Mark | Stands for | Meaning |
| --- | --- | --- |
| `B_` | builtin | a name of `__builtin__`, in place of the module and `Q_` |
| `G_` | global | a fixed name of the compiler, such as `G_new`, or a parameter, such as `G_1` |
| `W_` | witness | a protocol witness, from the type checker: `W_37module` |
| `V_` | variable | a temporary of the type checker, or an adapter that closures share, from codegen: `V_1closure_adapter` |
| `N_` | normalizer | a name from the normalizer or the deactorizer: `N_172iter` |
| `C_` | CPS | a continuation or its result, from the CPS pass: `C_cont` |
| `L_` | lambda lifter | the class of a closure, or a function moved to the top level: `L_178Cont` |
| `U_` | unboxed | a function that takes numbers without a box, from numeric specialisation, or the storage of a fixed array: `U_int_worker_dot_view` |

A name of the runtime starts with `$` instead of a mark.

Names combine step by step, so a symbol reads from left to right.
`stdQ_httpQ_ClientD_closeG_local` is:

```
std Q_ http Q_ Client D_ close G_local
```

that is `Client` in the module `std.http`, its method `close`, and the `G_local`
of that. A name that starts with a letter from `G_` to `U_` in the table follows
another name without a `D_`, as its own mark already separates the two:
`closeG_local`, not `closeD_G_local`.

In the compiler, `D_` is the constructor `Derived` of `Name` in `Acton.Syntax`,
and the marks from `G_` to `U_` are the constructor `Internal` with a `Prefix`,
which also has `E_` for type variables. `nameText` there gives their text.
Codegen adds `Q_`, `B_` and `$`.

### Names with `G_`

| Name | Meaning |
| --- | --- |
| `G_new` | the constructor: allocates the object and calls `__init__` |
| `G_newact` | the same for an actor |
| `G_methods` | the methods table, one per class |
| `G_class` | the C struct of the methods table, `Class` in Zig |
| `G_init` | an initializer that the compiler adds to a class. The constructor calls it before `__init__` |
| `G_local` | the body of an actor's method, which runs in the actor |
| `G_ext` | a copy of a top-level `NotImplemented` function for Zig to call, as Zig cannot call one that is `static inline`. See [Module initialization](../runtime/module_init.md) |

`Acton.Names` defines these names, except `G_ext`, which is in `Acton.CodeGen`.

Each module also has a function that initializes it, such as
`stdQ_argparseQ___init__`, and a flag that says whether that has run, such as
`stdQ_argparseQ_done$`.

### Numbered names

A name that a pass makes up as it goes has a number after the mark and then a
text that says what it is for. The text can be a name of another pass:
`L_10C_28cont` is the continuation `C_28cont`, which the lambda lifter moved to
the top level as its number 10. The numbers change when the code of the module
changes, so nothing outside the module may use such a name.

## Characters and reserved words

Two more marks make a name fit C. `mkCident` and `unCreserved` in
`Acton.CodeGen` add them:

- A character other than an ASCII letter, a digit, `_` or `$` becomes `X_`, its
  code point in hexadecimal and `_`: `ä` is `X_e4_`. The same goes for a digit
  at the start.
- A word of C gets `A_` in front, so `union` is `A_union`, where it stands
  alone: as a local variable, an attribute, a member of a methods table or a
  part of a module's name. The symbol of a function or a class does not need
  that, as it has the module or `B_` in front.
- `complex` is `complx`, as C has a macro `complex`.

The Zig file has these spellings too. The printer, `Acton.ZigSyntax`, puts the
words of Zig in quotes, as in `@"error"`.

## Which name a tool shows

In a Debug build each exported function has both names, at the same address.
`nm` lists both on macOS:

```
00000001000b6854 t _argparse.Args.get_bool
00000001000b6854 T _stdQ_argparseQ_ArgsD_get_bool
```

The dotted name comes from Zig. It starts with the last part of the module's
name only, so the functions of `std.argparse` and of a module `argparse` of a
project look the same. The symbol tells them apart.

- lldb prints the dotted name. `breakpoint set -n` takes the symbol, and where
  the function has debug info also the dotted name or just `get_bool`.
- `atos` prints the symbol.
- In a build with `--c-codegen` there is only the symbol.

## Back to the Acton name

Two places turn a symbol back into an Acton name:

- `unmangle_name` in `base/builtin/class_hierarchy.zig` does it for the name of
  a class, which the methods table holds as `stdQ_argparseQ_Args`. It drops a
  `B_` at the start and writes `.` for `Q_`. `type(x)` and the report of an
  unhandled exception use it.
- `demangle_acton` in `utils/lldb/acton.py` does it for any symbol, for the
  `acton` commands of lldb.

Neither can be exact, as nothing escapes a mark in a name of the source.
`TAG_SIZE` of `std.crypto.aead.aes_gcm` has a `G_`, and `demangle_acton` makes
it `TA.SIZE`. A method `bar` of a class `Foo` and a function `FooD_bar` even
have the same symbol. Use the result to show a name to a person, never to look
one up.
