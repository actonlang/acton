# Integrating a C library (zlib)

This is a guide to integrating C libraries in Acton code. We will use the zlib compression library, written in C, to build an Acton module that supports zlib compression and decompression.

We will only focus on the `inflate` and `deflate` functions in zlib. They are pure functions (meaning they only take some input and return some output, they do not have any side effects like writing to some shared state), that makes them easier to integrate than anything that does I/O. While zlib does expose functions to interact with files, we don't want to reimplement file related functionality since we already have this supported by the Acton stdlib.

## Create new project

Let's start by making a new Acton project, let's call it `acton-zlib`. New projects are created with an example "Hello world" app. Let's remove it and start from scratch.
```console
acton new acton-zlib
cd acton-zlib
rm src/*
```

## Acton's low level build system - the Zig build system
The Acton compiler parses .act source code, runs through all its compilation passes with type checking, CPS conversion, lambda lifting etc and finally produces Zig code. Internally, Acton then uses the Zig build system to compile the generated Zig code, and the C code of C libraries, to libraries and finally binary executables.

To add a C library dependency, it first needs to be buildable using the Zig build system, which means that it needs a `build.zig` file, the config file for the Zig build, somewhat similar to the CMakeLists.txt of CMake. Some projects have already adopted a `build.zig` in the upstream repo, like PCRE2 and the Boehm-Demers-Weiser GC (both of which are used by Acton). In some cases, there are forks of projects with `build.zig` added. Otherwise you will need to write one for yourself, which is usually simpler than it might first seem.

## Add the zlib C library as a Zig dependency

In the case of zlib, there is already [a repo available with a build.zig for zlib](https://github.com/allyourcodebase/zlib/). Navigate to the Tags page, find `1.3.1` and the link to the source files, i.e. `https://github.com/allyourcodebase/zlib/archive/refs/tags/1.3.1.tar.gz`.

Add it to our `acton-zlib` project:
```console
acton zig-pkg add https://github.com/allyourcodebase/zlib/archive/refs/tags/1.3.1.tar.gz zlib --artifact z
```

Note the `--artifact z` which is provided to instruct which library to link with. Headers from the zlib library, like `zlib.h`, will now become visible to C files in our project and the `z` library will be linked in with our executables. The easiest way to discover what the artifacts are called is by inspecting the `build.zig` file of the package. This particular zlib `build.zig` starts like this:

```zig
const std = @import("std");

pub fn build(b: *std.Build) void {
    const upstream = b.dependency("zlib", .{});
    const lib = b.addStaticLibrary(.{
        .name = "z",
        .target = b.standardTargetOptions(.{}),
        .optimize = b.standardOptimizeOption(.{}),
    });
    lib.linkLibC();
    lib.addCSourceFiles(.{
        .root = upstream.path(""),
        .files = &.{
            "adler32.c",
            "crc32.c",
...
```

It is the `.name` argument to `addStaticLibrary` that tells us the name of the artifact. Zig packages might expose multiple such artifacts, as is the case for [mbedtls](https://github.com/actonlang/mbedtls/blob/zig-build/build.zig).

`acton zig-pkg add` will fetch the package from the provided URL and save the hash sum to `Build.act`, resulting in:
```python
dependencies = {}

zig_dependencies = {
  "zlib": (
        url="https://github.com/allyourcodebase/zlib/archive/refs/tags/1.3.1.tar.gz",
        hash="122034ab2a12adf8016ffa76e48b4be3245ffd305193edba4d83058adbcfa749c107",
        artifacts=["z"]
    ),
}
```

## Create zlib.act Acton module

Next up we need to create the Acton `zlib` module. Open `src/zlib.act` and add a compress and decompress function:

```python
pure def compress(data: bytes) -> bytes:
    NotImplemented

pure def decompress(data: bytes) -> bytes:
    NotImplemented
```

The `NotImplemented` statement tells the compiler that the implementation is not written in Acton but rather external. When there is a `.ext.c` file, the compiler expects it to contain the implementations for the `NotImplemented` functions. Also note the explicit types. Normally the Acton compiler can infer types, but since there is no Acton code here, only C code, there is nothing to infer from.

Now create `src/zlib.ext.c`, which is where we will write the actual
implementation of these functions. The file must always define an
`__ext_init__` function. The module's generated initialization function calls
it once, when the module is loaded.

`__ext_init__` is for setting up the C state that the module's C functions
rely on, for example initializing a C library (libxml2 needs `xmlInitParser()`)
or seeding a random number generator. It must not depend on Acton code: do not
call functions or methods written in Acton, from this module or from any other
module. `__ext_init__` runs at the very start of the module's initialization,
before the module initializes its imports, its classes and its module-level
values. Acton code called from it could therefore find any of these not yet
initialized. The rule applies only to `__ext_init__`. The C functions that
implement the `NotImplemented` declarations are called from Acton code and
always run after it.

There is nothing to set up for zlib, so let's just create an empty function,
like so:

```c
void zlibQ___ext_init__() {}
```

Next, we need to fill in the C functions that map to the Acton functions `compress` and `decompress`. By invoking `acton build` we can get the compiler to generate a skeleton for these. We will also get a large error message, since there is no actual implementation:

```console
user@host$ acton build
... some large error message
```
Ignore the error and instead check the content of `out/types/zlib.c` and we will find the C functions we need, commented out:
```
#include "rts/common.h"
#include "out/types/zlib.h"
#include "src/zlib.ext.c"
B_bytes zlibQ_compress (B_bytes data);
/*
B_bytes zlibQ_compress (B_bytes data) {
    // NotImplemented
}
*/
B_bytes zlibQ_decompress (B_bytes data);
/*
B_bytes zlibQ_decompress (B_bytes data) {
    // NotImplemented
}
*/
int zlibQ_done$ = 0;
void zlibQ___init__ () {
    if (zlibQ_done$) return;
    zlibQ_done$ = 1;
    zlibQ___ext_init__ ();
}
```

Copy the commented-out skeleton into our own `src/zlib.ext.c`. Just in order to get something that compiles, let's just quickly let the functions return the input data. Since both input and output are `bytes`, this should now compile (and work at run time).
```c
B_bytes zlibQ_compress (B_bytes data) {
    return data;
}
B_bytes zlibQ_decompress (B_bytes data) {
    return data;
}
```

```console
user@host:~/acton-zlib$ acton build
Building project in /Users/user/acton-zlib
  Compiling zlib.act for release
   Finished compilation in   0.005 s
  Compiling test_zlib.act for release
   Finished compilation in   0.019 s
  Final compilation step
user@host:~/acton-zlib$
```

## Add a test module

Before we implement the body of the compress and decompress functions, we can write a small test module which will tell us when we've succeeded. We use some pre-known test data (which we could get from another language implementation):
```python
import testing
import zlib

def _test_roundtrip():
    for x in range(100):
        i = "hello".encode()
        c = zlib.compress(i)
        d = zlib.decompress(c)
        testing.assertEqual(i, d)

def _test_compress():
    for x in range(100):
        i = "hello".encode()
        c = zlib.compress(i)
        testing.assertEqual(c, b'x\x9c\xcbH\xcd\xc9\xc9\x07\x00\x06,\x02\x15')

def _test_decompress():
    for x in range(1000):
        c = b'x\x9c\xcbH\xcd\xc9\xc9\x07\x00\x06,\x02\x15'
        d = zlib.decompress(c)
        testing.assertEqual(d, b'hello')
```

Note how we run a few test iterations to get slightly better timing measurements for performance testing. Run the test with `acton test`:

```console
user@host:~/acton-zlib$ acton test

Tests - module test_zlib:
  decompress:            FAIL:  195 runs in 50.728ms
    testing.NotEqualError: Expected equal values but they are non-equal. A: b'x\x9c\xcbH\xcd\xc9\xc9\x07\x00\x06,\x02\x15' B: b'hello'
  compress:              FAIL:  197 runs in 50.886ms
    testing.NotEqualError: Expected equal values but they are non-equal. A: b'hello' B: b'x\x9c\xcbH\xcd\xc9\xc9\x07\x00\x06,\x02\x15'
  roundtrip:             OK:  226 runs in 50.890ms

2 out of 3 tests failed (26.354s)

user@host:~/acton-zlib$ 
```

As expected, the roundtrip test goes through, since we just return the input data while the compress and decompress tests fail.

## Implement the compress function

Now let's fill in the rest of the owl. Below is the body of the `zlibQ_compress` function. The bulk of this code is not particularly interesting to this guide as it has more to do with standard C usage of zlib, but a few things are worth noting.

```c
#include <zlib.h>
#include <limits.h>
#include <stdlib.h>
#include <string.h>

static struct B_ValueError zlibQ_output_too_long_error =
    STATIC_EXCEPTION(B_ValueError, "Zlib output is too long");
static struct B_MemoryError zlibQ_allocation_failed_error =
    STATIC_EXCEPTION(B_MemoryError, "Unable to allocate zlib output");

B_bytes zlibQ_compress(B_bytes data) {
    if (data->nbytes == 0) {
        return data;
    }

    // Prepare the zlib stream
    z_stream stream;
    memset(&stream, 0, sizeof(stream));
    int ret = deflateInit(&stream, Z_DEFAULT_COMPRESSION);
    if (ret != Z_OK) {
        RAISE(B_ValueError, $FORMAT("Unable to compress data, init error: %d", ret));
    }

    // The bytes of data can lie in several runs, which the chunk cursor
    // gives in turn
    act_chunks it;
    actBytesChunks(&it, data);
    const unsigned char *chunk = NULL;
    int64_t chunk_left = 0;
    int64_t input_left = data->nbytes;
    int64_t output_size = 64 * 1024;
    int64_t output_len = 0;
    Bytef *output_buffer = malloc(output_size);
    if (output_buffer == NULL) {
        deflateEnd(&stream);
        RAISE_EXC(&zlibQ_allocation_failed_error);
    }

    // zlib's per-call counts are uInt, and total_out can wrap on Windows.
    // Feed bounded pieces and keep the full output length ourselves.
    while (1) {
        if (stream.avail_in == 0 && input_left > 0) {
            if (chunk_left == 0)
                actChunkNext(&it, &chunk, &chunk_left);
            stream.next_in = (Bytef *)chunk;
            stream.avail_in = chunk_left > UINT_MAX ? UINT_MAX : (uInt)chunk_left;
            chunk += stream.avail_in;
            chunk_left -= stream.avail_in;
            input_left -= stream.avail_in;
        }
        if (output_len == output_size) {
            if (output_size == MAX_STR_LEN) {
                deflateEnd(&stream);
                free(output_buffer);
                RAISE_EXC(&zlibQ_output_too_long_error);
            }
            output_size = output_size > MAX_STR_LEN / 2 ? MAX_STR_LEN : output_size * 2;
            Bytef *grown = realloc(output_buffer, output_size);
            if (grown == NULL) {
                deflateEnd(&stream);
                free(output_buffer);
                RAISE_EXC(&zlibQ_allocation_failed_error);
            }
            output_buffer = grown;
        }
        int64_t output_left = output_size - output_len;
        uInt output_chunk = output_left > UINT_MAX ? UINT_MAX : (uInt)output_left;
        stream.avail_out = output_chunk;
        stream.next_out = output_buffer + output_len;

        ret = deflate(&stream, input_left == 0 ? Z_FINISH : Z_NO_FLUSH);
        output_len += output_chunk - stream.avail_out;
        if (ret == Z_STREAM_END) {
            break;
        }
        if (ret != Z_OK) {
            deflateEnd(&stream);
            free(output_buffer);
            RAISE(B_ValueError, $FORMAT("Unable to compress data, error: %d", ret));
        }
    }

    deflateEnd(&stream);
    B_bytes res = actBytesFromCStringLengthCopy((char *)output_buffer, output_len);
    free(output_buffer);
    return res;
}
```

Memory management is always top of mind when writing C, as it the case here. We can allocate memory via the Acton GC-heap malloc or just plain `malloc()` (the non-GC heap, to be explicit). Since `zlibQ_compress` is pure, we have no state leaking out of the function other than via its return value. All return values must be allocated on the Acton GC heap. The output buffer is only a temporary: it comes from plain `malloc()`, which the GC never scans, and it is freed on every way out of the function, after `actBytesFromCStringLengthCopy` has copied the output into a new bytes value on the GC heap. For class or actor methods, any allocation for class or actor attributes must be performed using the Acton GC malloc, since there is no destructor or similar where a free can be inserted, so using classic malloc would be bound to leak. Memory on the GC heap that is not going to contain any pointers can come from `acton_malloc_atomic`, a chunk of memory that will not be internally scanned by the GC, which saves a bit of time and thus improves GC performance. If we allocate structs that do carry pointers, they must use the normal `acton_malloc()`. Storing pointers into such memory later needs a write barrier, see [Storing pointers into GC memory](#storing-pointers-into-gc-memory).

Acton's own boxed scalars (`int`, `float`, `complex` and the fixed-width integer types) are allocated pointer-free in the same way, as are ranges and the digits of `bigint` values, and the garbage collector does not scan the integer attributes of objects either. So an integer that holds the address of an object does not keep the object alive. Keep a pointer in a `cptr` instead, see [Keeping a C pointer in an Acton value](#keeping-a-c-pointer-in-an-acton-value).

`actBytesFromCStringLengthCopy((char *)output_buffer, output_len)` copies exactly the bytes zlib wrote, including any embedded NUL bytes. The constructors without `Copy` borrow their input instead, which must then be permanent storage, see [Converting C buffers to Acton strings and bytes](#converting-c-buffers-to-acton-strings-and-bytes).

Also note how we convert Zlib errors to Acton exceptions where necessary.

Running the test, the `compress` test now passes while roundtrip has stopped working (since decompress is not implemented yet):

```console
user@host:~/acton-zlib$ acton test
Tests - module test_zlib:
  decompress:            FAIL:  158 runs in 50.175ms
    testing.NotEqualError: Expected equal values but they are non-equal. A: b'x\x9c\xcbH\xcd\xc9\xc9\x07\x00\x06,\x02\x15' B: b'hello'
  compress:              OK:  167 runs in 50.225ms
  roundtrip:             FAIL:  147 runs in 50.266ms
    testing.NotEqualError: Expected equal values but they are non-equal. A: b'hello' B: b'x\x9c\xcbH\xcd\xc9\xc9\x07\x00\x06,\x02\x15'

2 out of 3 tests failed (0.941s)

user@host:~/acton-zlib$ 
```

## Implement the decompress function

Much like the compress function, the decompress function mostly relates to how zlib itself and its interface works. We use the same wrappers and transform errors to exceptions.

```c
B_bytes zlibQ_decompress(B_bytes data) {
    if (data->nbytes == 0) {
        return data;
    }

    // Prepare the zlib stream
    z_stream stream;
    memset(&stream, 0, sizeof(stream));
    int ret = inflateInit(&stream);
    if (ret != Z_OK) {
        RAISE(B_ValueError, $FORMAT("Unable to decompress data, init error: %d", ret));
    }

    // The bytes of data can lie in several runs, which the chunk cursor
    // gives in turn
    act_chunks it;
    actBytesChunks(&it, data);
    const unsigned char *chunk = NULL;
    int64_t chunk_left = 0;
    int64_t input_left = data->nbytes;
    int64_t output_size = 64 * 1024;
    int64_t output_len = 0;
    Bytef *output_buffer = malloc(output_size);
    if (output_buffer == NULL) {
        inflateEnd(&stream);
        RAISE_EXC(&zlibQ_allocation_failed_error);
    }

    // Keep the full output length independently of zlib's per-call counts.
    while (1) {
        if (stream.avail_in == 0 && input_left > 0) {
            if (chunk_left == 0)
                actChunkNext(&it, &chunk, &chunk_left);
            stream.next_in = (Bytef *)chunk;
            stream.avail_in = chunk_left > UINT_MAX ? UINT_MAX : (uInt)chunk_left;
            chunk += stream.avail_in;
            chunk_left -= stream.avail_in;
            input_left -= stream.avail_in;
        }
        if (output_len == output_size) {
            if (output_size == MAX_STR_LEN) {
                inflateEnd(&stream);
                free(output_buffer);
                RAISE_EXC(&zlibQ_output_too_long_error);
            }
            output_size = output_size > MAX_STR_LEN / 2 ? MAX_STR_LEN : output_size * 2;
            Bytef *grown = realloc(output_buffer, output_size);
            if (grown == NULL) {
                inflateEnd(&stream);
                free(output_buffer);
                RAISE_EXC(&zlibQ_allocation_failed_error);
            }
            output_buffer = grown;
        }
        int64_t output_left = output_size - output_len;
        uInt output_chunk = output_left > UINT_MAX ? UINT_MAX : (uInt)output_left;
        stream.avail_out = output_chunk;
        stream.next_out = output_buffer + output_len;

        ret = inflate(&stream, Z_NO_FLUSH);
        output_len += output_chunk - stream.avail_out;
        if (ret == Z_STREAM_END) {
            break;
        }
        if (ret != Z_OK) {
            inflateEnd(&stream);
            free(output_buffer);
            RAISE(B_ValueError, $FORMAT("Unable to decompress data, error: %d", ret));
        }
    }

    inflateEnd(&stream);
    B_bytes res = actBytesFromCStringLengthCopy((char *)output_buffer, output_len);
    free(output_buffer);
    return res;
}
```

## Final test

```console
user@host:~/acton-zlib$ acton test

Tests - module test_zlib:
  decompress:            OK:   42 runs in 51.065ms
  compress:              OK:   25 runs in 50.032ms
  roundtrip:             OK:   24 runs in 50.053ms

All 3 tests passed (0.738s)

user@host:~/acton-zlib$ 
```

And with that, we're done! A simple wrapper around zlib, which is also available [on GitHub](https://github.com/actonlang/acton-zlib) if you want to study it further.

## Classes with their fields in Zig

A class can hold fields that Acton code does not see. When the `__init__` of a
class is `NotImplemented`, the struct of its objects is written in Zig, along
with `__init__` and the other `NotImplemented` methods. Here is a class in
`handle.act`:

```python
class Handle:
    pure def __init__(self, n: int, name: str) -> None:
        NotImplemented

    pure def get(self) -> int:
        NotImplemented
```

As with functions, there is no Acton code to infer the types and effects of
the methods from, so they are declared.

The Zig is in `handle.ext.zig` next to `handle.act`. It has a struct with the
name of the class, and the methods are functions of the struct:

```zig
const acton = @import("acton_zig");
const rt = acton.rt;
const Str = acton.common.Str;
const State = acton.common.State;

const methods = @extern(*rt.Class, .{ .name = "exampleQ_handleQ_HandleG_methods" });

pub const Handle = extern struct {
    class: *const rt.Class,
    n: i64,
    name: ?*Str,

    pub fn __init__(self: *Handle, n: i64, name: ?*Str) ?*rt.NoneType {
        self.n = n;
        rt.store(&self.name, name);
        return null;
    }

    pub fn get(self: *Handle) i64 {
        return self.n;
    }

    pub fn __serialize__(self: *Handle, state: *State) void {
        rt.serializeRaw(rt.native.int, &self.n, state);
        rt.step_serialize(self.name, state);
    }

    pub fn __deserialize__(restored: ?*Handle, state: ?*State) *Handle {
        const self = restored orelse new: {
            const self = rt.new(Handle, methods);
            rt.dregister(self, state orelse return self);
            break :new self;
        };
        self.n = rt.deserializeRaw(rt.native.int, state);
        rt.store(&self.name, @ptrCast(@alignCast(rt.step_deserialize(state))));
        return self;
    }
};
```

- The first field is `class`. The attributes that the class declares in Acton,
  if any, follow with the same names and types and in the same order. After
  them come the fields that only this file knows of, as `n` and `name` here.
- A pointer to an Acton object is kept in a field of pointer type, where the
  garbage collector finds it, and is stored with `rt.store`, see
  [Storing pointers into GC memory](#storing-pointers-into-gc-memory).
- `__serialize__` writes the fields of an object, and `__deserialize__` makes
  an object from them. `methods` is the methods table of the class. Its name
  has the project, the module and the class in it, here of the project
  `example`.

A module has its `NotImplemented` functions and methods either in an
`.ext.zig` or in an `.ext.c`, not in both. An `.ext.zig` can call C functions
that another file of the project or a library has, by declaring them as
`extern fn`.

A class with its struct in an `.ext.zig` cannot be subclassed, as the
attributes of the subclass would have the place of the other fields.

## Classes written in C

With `--c-codegen`, the struct of the objects of a class can be in C instead,
in an `.ext.c`. The compiler then leaves the instance struct of a class whose
`__init__` is `NotImplemented`, as that of `Handle` above, to the C extension,
along with `__init__` and the other `NotImplemented` methods. Without the
option the build stops with a message that names the class.

The compiler does the same for a class whose body is `NotImplemented` when
no ancestor of the class defines `__init__`, which `value` and `object` only
declare. Such a class has no constructor, and the C extension makes its
objects with `acton_new`.

The declarations of the methods give the C functions their form. The generated
header of the module in `out/types` gives the name of the
struct, here `struct exampleQ_handleQ_Handle` for the module `handle` of the
project `example`, and the generated `.c` file holds the skeletons of the
methods. The struct starts with `$class`, a pointer to the class struct. Next
to the struct, the C extension defines its field list, a macro with the name
of the struct followed by `G_GCFIELDS`, which applies `F` to every member
after `$class`:

```c
struct exampleQ_handleQ_Handle {
    struct exampleQ_handleQ_HandleG_class *$class;
    int64_t n;
    B_str name;
};
#define exampleQ_handleQ_HandleG_GCFIELDS(F, X) \
    F(struct exampleQ_handleQ_Handle, n, X) \
    F(struct exampleQ_handleQ_Handle, name, X)

B_NoneType exampleQ_handleQ_HandleD___init__(exampleQ_handleQ_Handle self, int64_t n, B_str name) {
    self->n = n;
    ACTON_STORE(self, self->name, name);
    return B_None;
}

int64_t exampleQ_handleQ_HandleD_get(exampleQ_handleQ_Handle self) {
    return self->n;
}
```

`__init__` stores `name` through the write barrier, see
[Storing pointers into GC memory](#storing-pointers-into-gc-memory).

When the program starts, the module makes a descriptor of the members of
pointer type from the list and stores it in the class struct, where the
garbage collector reads it: it scans the members of pointer type of an
object of the class and no other member. The struct and its list follow
these rules:

- Every member in the list is a pointer, also an atomic one, or a scalar: an
  integer, a floating point number, a `bool`, an enumeration, a complex
  number or a vector of numbers.
- A pointer to GC memory is kept in a member of pointer type.
- A member of a nested struct is named by its path, as `pos.x` names the
  member `x` of a struct member `pos`. An array has no place in the struct:
  allocate it on its own and keep a pointer to it.
- An attribute that the class declares in Acton, which the methods written in
  Acton read and write, is a member of the same name and C type.

The generated constructor and deserializer allocate the objects of the class
from the memory that the list asks for. C code that makes objects of the
class asks for the same, as where the class has no constructor or where the C
extension writes its deserializer itself: it passes the macro with the name
of the struct followed by `G_GCKIND`, which the generated header defines from
the list, as the kind to `acton_new`. Without a member of pointer type the
garbage collector does not scan that memory, and it is not cleared:
`__init__`, or the C code that makes an object, writes every member, and
after `deserialize` only the attributes that the class declares in Acton hold
values. With a member of pointer type the memory starts cleared.

Only the C extension declares the struct, so the objects of the class can be
used only in its module. Another module can create them and pass them on,
but it sees the struct as an incomplete type, so the C compiler stops the
build where that module calls a method of the class or reads an attribute.

A class written in C cannot be subclassed, neither in its module nor in
another one. It can itself subclass only classes whose objects hold no
attributes: `value`, which a class subclasses when it names no other,
`object`, and classes that declare no attributes and subclass only such
classes, but not `Exception`, whose objects hold attributes. So the
struct written in C never has to follow the layout of the struct of another
class: after `$class`, it holds the members that the C code needs, the
attributes that the class declares in Acton among them.

The generated `.c` file checks the list after it includes the C extension. The
build stops:

- if the C extension defines no list, with a message that names the macro to
  define,
- if a member in the list is neither a pointer nor a scalar,
- if a word of the struct after `$class` lies in no member in the list, such
  as the word of a member that the list leaves out or a word of alignment
  padding,
- if a class subclasses the class, with a message that states the rule,
- if the class subclasses a class whose objects hold attributes, with a
  message that states the rule.

The check covers 64 words, or more if the class declares more attributes in
Acton. A larger instance struct written in C stops the build.

## Storing pointers into GC memory

In generational mode (`ACTON_GC_MODE=generational`, see
[build options](../compilation/build_options.md#gc-mode)) a minor collection
does not scan the whole heap. It rescans only the marked objects of the heap
blocks that the program recorded as written since the previous collection,
through a write barrier. Generated Acton code has the barrier built in. C code
that stores a pointer to GC memory into GC memory must add it itself; a missing
barrier lets the collector free an object that is still in use. The macros are
in `rts/wbar.h`, which `rts/common.h` includes:

1. After storing a GC pointer `v` into a field of a GC object `obj`, also a
   `cptr` or `?cptr` field, call `ACTON_WBAR(obj, &obj->field, v)`, or write
   the store as `ACTON_STORE(obj, obj->field, v)`. `obj` is the start of the
   object that holds the field; pass `NULL` if the code only has a pointer to
   a struct inside it.
2. Before copying, moving or sorting pointers in bulk into a GC object
   (`memcpy`, `memmove`, a copy loop, reversing or sorting an array in place),
   call `ACTON_WBAR_RANGE(obj, dst, nbytes)` over the destination.
3. No barrier is needed for stores into an object that the same function
   allocated and has held in a local variable since, for stores of `NULL`,
   `None`, integers or static objects, and for stores into stack variables,
   C globals, `malloc` memory or memory from `acton_malloc_atomic`. An object
   reached through a new object is not new itself: filling the array of a list
   returned by `B_listD_new` needs barriers. A barrier is always safe.
4. The result of `acton_realloc` is not a new object: it may be the old one.
5. Memory that a C library writes pointers into by itself, such as libuv
   handles and requests, comes from `acton_malloc_rescanned()`, which every
   collection rescans. Threads that the collector does not stop, like libuv's
   thread pool, must not write GC pointers into GC memory at all.
6. Test with `acton test --gc-check` (or `ACTON_GC_CHECK=1`), which runs the
   collector's write-barrier checker at every collection and exits with
   status 70 when it finds a store without its barrier.

```c
B_NoneType fooQ_ThingD_set_name(fooQ_Thing self, B_str name) {
    ACTON_STORE(self, self->name, name);
    return B_None;
}
```

## Keeping a C pointer in an Acton value

C code often keeps a pointer from one call to the next: the handle of a C
library, or state that it allocated. It keeps it in a `cptr`, the builtin type
for a C pointer, or in a `?cptr` when there may be no pointer. A `cptr` holds
an address. C code never gives Acton code a `cptr` that is `NULL`, but `--db`
and `deserialize` give one back as `NULL`, as the last item below says.
A `?cptr` holds an address or `None`, and C code sees `None` as `NULL`. Only a
module with a C extension, which is a module with `NotImplemented` bodies, can
name the type, also in `?cptr`. Other modules cannot name it, but they can hold
a `cptr` or a `?cptr` that they get, as an attribute of a class or the result
of a function, and test a `?cptr` with `is None`.

```python
class Parser(object):
    _state: ?cptr

    def __init__(self):
        self._state = None
        self._open()

    def _open(self) -> None:
        NotImplemented

    def is_open(self) -> bool:
        return self._state is not None
```

In C, a `cptr` and a `?cptr` are a `void *` in fields, parameters and results,
spelled `$WORD` in the generated code, and `None` is `NULL`:

```c
B_NoneType fooQ_ParserD__open(fooQ_Parser self) {
    struct foo_state *state = acton_malloc(sizeof(*state));
    foo_state_init(state);
    ACTON_STORE(self, self->_state, state);
    return B_None;
}
```

- Only C code makes a `cptr`, and Acton code writes `None` for no pointer. A C
  function that can give `NULL` declares its result `?cptr`, and one that
  accepts `NULL` declares its parameter `?cptr`. A `cptr` that C code returns
  or passes to Acton code is never `NULL`. A `cptr` parameter of a C function
  can still be `NULL`, when Acton code passes a `cptr` that a restore gave
  back.
- `p is None` and `p is not None` test a `?cptr`. Inside
  `if p is not None:`, a local variable or a parameter `p` is a `cptr` and
  can be passed where a `cptr` is wanted. An attribute such as `self._state`
  stays a `?cptr` there. A state variable of an actor is a `cptr` there too,
  but a `proc` that the branch calls can set it to `None`. So copy an
  attribute or a state variable to a local variable first.
- `==` and `!=` compare addresses, and `None` equals only `None`. A `cptr` has
  no hash and no order, so it is no dict key or set element. Acton code
  cannot turn it into an integer, or make one from an integer or a string.
- `str(p)` is `cptr(...)`, without the address, also in a list, a tuple, a
  dict and a log record, and a `?cptr` that is `None` prints as `None`. A
  `cptr` seen as a `value`, as in a `list[value]`, prints as every value
  does: `<cptr object at 0x...>`, the address of its box. `bool` of a `cptr`
  is `True`.
- Store into a `cptr` or `?cptr` field with `ACTON_STORE`, as rule 1 above
  says. A pointer to C memory needs no barrier, but the barrier is never
  wrong, and a store of `NULL` needs none. Generated code stores a pointer
  with the barrier, like an object reference.
- A `cptr` to GC memory keeps that memory alive wherever the value is: in an
  attribute, a local, a list or tuple, generic code or a message. A `cptr` or
  `?cptr` gets a box only in a container, in generic code and as the result of
  a `proc` or an action, and the box is memory that the collector scans.
  A `?cptr` that is `None` is `None` there, not a box. C code that takes such
  a value out of a list unboxes it with `fromB_cptr(x)`, which gives `NULL` for
  `None`, and C code that puts one in boxes it with `toB_cptr(p)`, which gives
  `None` for `NULL`. The same holds for the argument of an action value that
  C code calls through `__asyn__`, for a result that C code passes on with
  `$R_CONT`, and for a C method whose parameter or result a parent class
  declares as a type variable.
- A `cptr` frees nothing. C memory is freed by C code: in a close method, in
  `__cleanup__` or in a finalizer that the C code registers.
- `--db` and `deserialize` give back every pointer as `NULL`, since an
  address means nothing in another process. A `?cptr` comes back as `None`,
  which C code takes as a closed or not yet opened resource: an actor can
  open it again in `__resume__`, a class on its next use. A `cptr` comes back
  `NULL`, against its type, wherever it was saved: in an attribute, in an
  argument of a message that one actor sent to another, and in a closure,
  which includes a timer and a local variable that lives across an await. So
  keep a pointer that a restore may meet in a `?cptr`. A plain `cptr` suits a
  value that C has just made and that Acton code uses before its message
  ends or awaits, and an argument of a message that C code sends from the
  event loop, which a restore never runs again. An actor that holds a `cptr`
  in an attribute gets it back `NULL`. Its own `__resume__` has to notice
  that, give up and report it through a callback of its owner, since neither
  the compiler nor the RTS does that for it.

## Converting C buffers to Acton strings and bytes

The string constructors validate UTF-8 and count Unicode characters. Use an
explicit byte length when the input can contain NUL characters:

| Function | Input | Storage |
| --- | --- | --- |
| `actStrFromCString(s)` | NUL-terminated UTF-8 | Borrowed |
| `actStrFromCStringCopy(s)` | NUL-terminated UTF-8 | Copied |
| `actStrFromCStringLength(s, n)` | `n` UTF-8 bytes | Borrowed |
| `actStrFromCStringLengthCopy(s, n)` | `n` UTF-8 bytes | Copied |

Borrowed input must be permanent storage that is never freed or changed, such
as a string literal or a static table: other values made from the result can
share it, so it has to outlive all of them. Memory from `acton_malloc()` and
`acton_malloc_atomic()` does not qualify. Use `Copy` for it, for stack
buffers, for buffers that will be modified or freed, and for memory owned by
a C library that may release it. NUL bytes within the length are part of the
Acton string. Empty strings and one-byte ASCII strings may reuse immutable
singleton values.

To build a result in place instead of copying it, `actStrUnfilled(nchars,
nbytes)` and `actBytesUnfilled(n)` return a new value whose data the C code
writes before anything else uses the value. The data of a str must be valid
UTF-8 of exactly `nchars` characters:

```c
B_str greeting = actStrUnfilled(5, 6);
memcpy(greeting->bytes, "h\xc3\xa9llo", 6);
```

The data of an Acton string is `nbytes` long, with no NUL after it. For a C
API that takes a C string, `actStrToCString(s, nul_error)` returns a
NUL-terminated copy and raises `nul_error` if `s` contains a NUL.

For bytes, `actBytesFromCString(s)` borrows a NUL-terminated buffer up to its
first NUL. Use `actBytesFromCStringLength(s, n)` for binary data. It borrows
exactly `n` bytes, including embedded NUL bytes, and accepts an unterminated
buffer. Both borrow, so the buffer must be permanent storage, as for strings.

Use `actBytesFromCStringCopy(s)` or `actBytesFromCStringLengthCopy(s, n)` when
the input can change or be freed. Both length variants take an `int64_t`.

## Reading strings and bytes

A `str` or `bytes` value is either flat, with its `nbytes` bytes in one run
that its `bytes` field points to, or a node, whose `bytes` field is `NULL`
and whose bytes lie in the values it is made of. C code reads a value
through these functions, which take both kinds:

| Function | Gives |
| --- | --- |
| `actStrCopyTo(dst, s)`, `actBytesCopyTo(dst, b)` | All `nbytes` bytes, copied to `dst` |
| `actStrRead(s, &copy)`, `actBytesRead(b, &copy)` | A pointer to all the bytes in one run |
| `actStrChunks(&it, s)`, `actBytesChunks(&it, b)`, `actChunkNext(&it, &p, &n)` | Each run of bytes in turn |
| `actStrFlat(s)`, `actBytesFlat(b)` | A flat value with the same bytes |
| `B_str_eq(a, b)`, `B_str_eq_lit(s, lit, n)` | Whether two strs, or a str and `n` bytes, are equal |

`actStrRead` and `actBytesRead` return the value's own bytes when it is
flat. For a node they copy the bytes to memory from `malloc()`, store it in
`copy` and return it, so the caller frees `copy` when it is done, also when
it leaves on an exception; `free(NULL)` does nothing. They raise
`MemoryError` when the copy cannot be allocated:

```c
unsigned char *copy = NULL;
const unsigned char *p = actBytesRead(data, &copy);
sha256(p, data->nbytes, digest);
free(copy);
```

The chunk cursor reads without a copy, one run at a time:

```c
act_chunks it;
actBytesChunks(&it, data);
const unsigned char *p;
int64_t n;
while (actChunkNext(&it, &p, &n))
    sha256_update(&ctx, p, n);
```

C code that returns the value, or a part of it, to Acton, or keeps it in an
object, takes `actStrFlat(s)` or `actBytesFlat(b)`, the value itself when it
is flat, and reads its `bytes` field after that. A pointer into the bytes of
a value is valid while the value is reachable.

## Reading lists

The elements of a `list` lie in one array, `data`, which holds `length`
elements. The elements of an `ilist` can be spread over many arrays, and its
`data` is then `NULL`. C code reads an `ilist` one element at a time with
`B_ilist_getitem(il, i)`, or one run of elements at a time:

```c
for (int64_t i = 0; i < il->length;) {
    int64_t start, n;
    $WORD *run = B_ilist_run(il, i, &start, &n);
    for (; i < start + n; i++)
        use(run[i - start]);
}
```

`B_ilist_run` gives the run that holds element `i`, the index of its first
element and its length. A run is never changed, and it is valid while the
`ilist` is reachable.
