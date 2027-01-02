# Acton Base - Standard Library & Runtime System

The base directory contains the Acton standard library and runtime system (RTS), providing core functionality for all Acton programs.

## Quick Reference

### Directory Structure
```
base/
├── src/                  # Standard library modules (Acton)
├── builtin/             # Builtin types implementation (Zig, with C headers)
├── rts/                 # Runtime system (C/Zig)
├── rt.zig               # What generated Zig calls
├── c_checks.zig         # Checks Zig's structs and functions against the C headers
├── build.zig            # Build configuration
└── Build.act          # Package definition
```

### Build Commands
```bash
# Build base (included in main build)
make

# Run stdlib tests
make test-stdlib

# Build specific module
cd base && zig build
```

## Standard Library Modules (`src/`)

### Core Modules

#### `__builtin__.act`
- Fundamental types and functions
- Imported implicitly in all modules
- Interfaces to the builtins in `builtin/`
- Env and its service actors: env.vars (EnvVar), env.stdio (Stdio) and
  env.process (EnvProcess, which starts Process and RunProcess), with their
  code in `builtin/env.zig` and `builtin/process.zig`
- env.random (EnvRandom), a class whose methods run in the calling actor,
  with secure random bytes from a per-thread ChaCha8 generator in
  `base/__root.zig`, and the Random protocol it implements
- The compiler writes the witness objects of the extensions in
  `__builtin__.act`, such as that of EnvRandom(Random), into the generated Zig.
  `NotImplemented` methods of an extension are in a struct in `builtin/`, such
  as `ShowD_slice` in `slice.zig`
- A method in `__builtin__.act` cannot share its name with a builtin type
  (`int`, `bytes`, `u64`, ...): inside the class or protocol body the method
  hides the type

#### `file.act` / `file.ext.zig`
- File I/O operations
- Path manipulation
- Directory operations

#### `net.act` / `net.ext.zig`
- TCP/UDP networking
- DNS resolution
- Socket operations

#### `time.act` / `time.ext.zig`
- Time operations
- Sleep/delay functions
- Time formatting

#### `testing.act` / `testing.ext.zig`
- Test types the compiler discovers tests by (`SyncT`, `AsyncT`, `EnvT`,
  `UnitTest`, ...), `PerfLoop` and the asserts
- `TestRandom`, the `t.random` of `SyncT`, `AsyncT` and `EnvT`, which draws
  from a generator that `std.testing.runner` seeds for every run
- The runner that the generated `test_main` calls is `std.testing.runner`
  in `std/src/testing/runner.act`

#### `logging.act` / `logging.ext.zig`, `fs.act`, `matrix.act`

### Modules in std

Every other library module (json, xml, re, http, base64, math, random,
argparse, diff, term, ...) lives in `std/src/` and is imported as
`std.<name>`. Inside the std project a module imports its siblings by their
bare names. A std module named like a base module shadows the base module
for every std module, so std has no module named `testing`.

## Builtin Types (`builtin/`)

### Type Implementation Pattern
A type is one Zig struct with its fields and methods, in `<type>.zig`. The
methods have their names in Acton. An extension of it by a protocol is a struct
next to it. `<type>.h` declares the same for the RTS and C extensions, and the
build checks the two against each other.

```zig
// struct B_slice in slice.h
pub const Slice = extern struct {
    class: *Class,
    start: ?*i64,
    stop: ?*i64,
    step: ?*i64,

    pub const c_name = "struct B_slice";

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

[docs/acton-dev-guide/src/runtime/zig.md](../docs/acton-dev-guide/src/runtime/zig.md)
has the rules for Zig in base, the checks and the tags such as `c_name`.

### Core Types

#### Numeric Types
- `int.zig` - The fixed-width ints `int` (64 bits), `i32`, `i16`, `i8`,
  `u64`, `u32`, `u16`, `u8` and `u1`, written once for every type with Zig
  comptime. `int.h` has what C inlines: their box structs, the box
  functions and the `/`, `//` and `%` functions, written out for each type,
  and checks of the C layouts that `int.zig` mirrors
- `bigint.zig`, `bigint.h` - Arbitrary precision integers
- `float.zig`, `float.h` - 64-bit floating point
- `complex.zig`, `complx.h` - Complex numbers

#### Collections
- `list.zig`, `list.h` - Dynamic arrays
- `dict.zig`, `dict.h` - Hash maps
- `set.zig`, `set.h` - Hash sets
- `tuple.zig`, `tuple.h` - Immutable sequences
- `ilist.zig`, `idict.zig`, `iset.zig` and their headers - Immutable collections

#### Text and Binary
- `str.zig`, `str.h` - Unicode strings (str) and binary data (bytes and
  bytearray), with `str_nodes.zig` and `str_simd.zig`
- `str_format.zig` - The `%` operator, interpolated strings and the str of numbers

### Memory Management
Objects are garbage collected, by a fork of the Boehm GC. Zig allocates them
with the functions of `common.zig`, such as `new`, `make` and `alloc`, which
take the collector kind from the type. A store of a pointer into an object that
is not new needs the write barrier of `rts/wbar.zig`. See
[docs/acton-dev-guide/src/runtime/memory.md](../docs/acton-dev-guide/src/runtime/memory.md).

## Runtime System (`rts/`)

### Core Components

#### `rts.c/h`
- Main runtime initialization
- Actor system setup
- Scheduler initialization

#### `q.c/h`
- Actor message queues
- Lock-free implementations
- Message routing

#### `io.c/h`
- Async I/O with libuv
- File descriptors
- Network operations

#### `gc.zig`, `wbar.zig`, `wbar.h`
- Allocators of collector memory for APIs in Zig
- The write barrier

### Actor Runtime
- Lightweight actors
- Message passing
- Scheduling
- Distribution support

## Adding Standard Library Modules

### 1. Pure Acton Module
```acton
# src/mymodule.act
def my_function(x: int) -> int:
    return x * 2

class MyClass:
    def method(self) -> str:
        return "hello"
```

### 2. Module with an Extension in Zig
```acton
# src/mymodule.act
def native_function(x: int) -> int:
    NotImplemented
```

```zig
// src/mymodule.ext.zig
pub fn native_function(x: i64) i64 {
    return x * 2;
}
```

A project can have a `.ext.c` instead, for code in C. The one or the other has
all `NotImplemented` bodies of a module.

### 3. Update Configuration
```toml
# base/Build.act
[dependencies]
mymodule = { path = "src/mymodule.act" }
```

## Working with Builtins

### Adding Methods to Builtin Types

1. **Declare it in the class** (`__builtin__.act`):
```acton
class list[A] (object):
    def my_new_method(self, n: int) -> A:
        NotImplemented
```

2. **Implement it in the struct of the type** (`builtin/list.zig`):
```zig
pub const List = extern struct {
    ...
    pub fn my_new_method(l: *List, n: i64) callconv(.c) Word {
        ...
    }
};
```

`c_exports` at the end of the file exports the `pub` methods of `List`.

## Testing

### Unit Tests
- Place in `test/stdlib_auto/`
- Naming: `test_module.act`
- Auto-discovered by test runner

### Extension Tests
- Test through Acton interface
- Use `testing` module assertions
- Verify memory management

### Performance Tests
- Use `test/perf/` for benchmarks
- Compare against Python/C baselines
- Track regression

## Common Patterns

### Error Handling
```zig
if (s.len == 0)
    common.ValueError.raise("empty name of {s}", .{what});
```

A raise jumps out of the Zig functions that called it, so a function that can
raise has no `defer` or `errdefer`.

### Protocol Implementation
```zig
// The witness of Eq for list holds the one for its elements
const EqD_list = extern struct {
    class: *Class,
    elem: *Eq,

    pub const c_name = "struct B_EqD_list";
    pub const c_fields = .{ .elem = "W_EqD_AD_EqD_list" };

    pub fn __eq__(wit: *EqD_list, a: *List, b: *List) callconv(.c) bool {
        return a.eq(b, wit.elem);
    }
};
```

### Async Operations
I/O goes through libuv, in the event loop of the worker thread. `net.ext.zig`
is the example to follow, and
[docs/acton-dev-guide/src/runtime/io_memory.md](../docs/acton-dev-guide/src/runtime/io_memory.md)
says what memory its requests live in.

## Performance Guidelines

1. **String Operations**
   - Use views when possible
   - Avoid unnecessary copies
   - Cache length calculations

2. **Collections**
   - Preallocate when size known
   - Use appropriate data structure
   - Consider memory locality

3. **I/O Operations**
   - Always async in actors
   - Buffer when appropriate
   - Use libuv efficiently

## Debugging

### Print Debugging
```zig
// In Zig, to stderr
std.debug.print("value={d}\n", .{val});
```

### GDB
```bash
# Run with GDB
gdb ./program
(gdb) break function_name
(gdb) run
```

### Memory Debugging
- Use Valgrind for leaks
- `make test-gc-check` runs the tests with the checks of the collector

## Integration Notes

- Standard library available to all Acton programs
- Modules lazy-loaded on import
- The `.ext.zig` or `.ext.c` of a module is compiled and linked with it
- Type information preserved at runtime