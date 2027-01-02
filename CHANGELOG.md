# Changelog

## Unreleased

Acton now specializes generic loops such as summing a list or counting
values below a threshold. With the builtin `int` and `float` operations,
these loops can work directly with the numbers and avoid allocating
temporary objects on each iteration. [#3663] [#3673]

Lists and dictionaries can also store numbers directly. Numeric lists can
store their elements unboxed, and dictionaries can store integer keys inline.
This reduces memory use and the work of the garbage collector. Both changes
work with the Zig and C backends. [#3676] [#3679]

### Language
- Treat `ilist`, `idict`, and `iset` as subclasses of `value`, like `str`
  and `bytes`. Parameters typed as `object` no longer accept them; use
  `value` or a suitable collection protocol for APIs that accept immutable
  collections. [#3617]

### Compiler & Build
- Specialize eligible generic functions for `int` and `float` with either
  backend. A list sum can specialize with just a `Plus` constraint, and a
  loop that counts values below a threshold can specialize with `Ord`.
  The compiler also handles scalar loops and supported accesses to arrays,
  matrices, and `FixedArray` values. Each call checks the supplied protocol
  implementations once and uses the original generic loop if they differ
  from those the compiler specialized for. Integer true division keeps its
  floating-point result type in comparisons and enclosing calls. [#3663] [#3673]
- Generate and compile Zig by default, including project modules,
  dependencies, base, and std. Use `--c-codegen` to select C instead;
  build-time module generators use the selected backend too.
  [#3646] [#3664]
- Optimize loops over `array[float]` and `matrix[float]` while preserving
  accumulation order. Check bounds before entering the fast path and fall
  back to checked accesses when a guard fails. Dense fused matrix products
  can use SME on supported Apple silicon. [#3646] [#3653] [#3664]
- Generate Zig faster and make it easier to inspect: each class groups
  its fields, methods, and constructor in one struct, and a syntax-aware
  printer omits unused variables, unnecessary parameter copies, and excess
  parentheses. [#3659] [#3662]
- Shorten debug builds of large generated Zig modules with many string
  and list literals. Reduce repeated inlining and helper debug information,
  and update the bundled Zig to compile inlined calls faster. [#3666] [#3667]
- Compile cross-module calls to overridden methods and functions with
  explicit signatures using their declared interface types. Avoid generated
  name collisions with attributes named `class` and captured variables or
  functions named `fields`, `obj`, `state`, or `self`. Locals first assigned
  inside a branch can also shadow a module-level function without causing
  an undeclared-variable error in generated Zig. [#3664] [#3669]
- Implement native function and method bodies in `<module>.ext.zig` beside
  the Acton source, as an alternative to `.ext.c`. Incremental builds and
  watch mode track imported and embedded project files too. `std.fixedarray`
  now uses this extension path. [#3645]
- Make debug programs smaller and quicker to build by loading base and its
  bundled C libraries from one cached shared library, `libActon`, per build
  configuration. This is the default for native macOS and Linux builds,
  except musl targets. Undefined-behavior sanitizer handlers are shared too,
  further reducing the size of small debug executables. [#3626] [#3628]
- Reuse compiled base and bundled C libraries across projects in different
  directories, reducing the cost of building a new project. Zig now runs
  in the build root, `out/zig`, so library cache keys no longer depend on the
  project's absolute path. [#3618]
- Update the bundled Zig to `0.18.0-dev.1240+acton.11`, fixing incorrect
  one-character strings in project dynamic libraries on macOS, where
  `"k" + "e" + "pt"` could become `"kkpt"`. C-header translation also handles
  inline assembly memory barriers, vector subscripts, same-width integer
  casts, and `__builtin_classify_type`. [#3621] [#3627] [#3667]
- Pack generated class instances more tightly by placing each class's
  pointer fields before its optional and other scalar fields, after the
  inherited fields. Closures and continuations use the same ordering for
  captured values. [#3616]
- Check the layouts, function declarations, variable sizes, and constants
  shared by base's Zig code and C headers when building base. Mismatches in
  the checked declarations now stop the build. Field checks also distinguish
  pointers from scalars, catching mismatches that could give the collector
  an incorrect object layout. Extend the checks to standard-library Zig
  extensions, declarations from their native dependencies, and builtin
  collection, string, and byte layouts.
  [#3624] [#3630] [#3645] [#3655] [#3660] [#3668] [#3670]
- Fix x86_64 Linux builds of base and std failing with
  `c_checks_copy: two different sets of checks` after a source change.
  [#3660]
- Compile assignments to `FixedArray[8, float]` attributes correctly on
  x86_64 with the C backend. [#3646]

### CLI & Project Workflow
- Resolve project modules and imports in `acton doc` as in `acton build`,
  including when run from a subdirectory. Fetch dependencies only when an
  imported package's interface is needed. HTML pages link project types to
  their definitions without linking to absent dependency or system pages.
  [#3648]
- Add `--static` to embed base in a debug program so it can be copied
  without the cached `libActon`. System libraries remain runtime
  dependencies. [#3626]

### Standard Library
- Store elements of fresh `list[int]` and `list[float]` literals in buffers
  that the garbage collector can skip on 64-bit targets. Both backends can
  read, iterate, and append numeric values directly, and also accept boxed
  lists of the same type. Checked indexing, mutations during iteration, and
  the serialized format are preserved. Restored lists use boxed storage.
  [#3676]
- Store keys of `dict[int, V]` directly in the table when using the builtin
  integer hashing and equality. This reduces memory use and speeds up
  lookups and inserts. Both backends can use raw keys even when the value
  type is generic. Dictionaries with custom hashing and equality keep boxed
  keys. Insertion order and the serialized format are preserved. [#3679]
- Add `list.reserve(n)` to make room for at least `n` items in total without
  changing the contents or length. Reservations never shrink the list;
  appending beyond them grows it normally. Negative requests raise
  `ValueError`. [#3676]
- Add `std.linalg` with `SizedMatrix[R, C, A]` and `SizedVectorView[N, A]`
  for matrices and vectors whose dimensions are checked by the compiler.
  Transposes, rows, and columns share storage and preserve known dimensions.
  `sized_product` checks compatible dimensions at compile time; `product`
  accepts ordinary matrices and checks them at runtime. Both allocate a
  fresh result. Floating-point products and `dot_view` use fused
  multiply-add with one rounding per step; dense products use the optimized
  matrix kernel with the default Zig backend. Custom `MulAdd`
  implementations retain their own behavior. [#3665]
- Allow generic array length, iteration, and construction from an iterable
  with only an `ArrayElement` constraint. Membership tests still require
  `Eq`. [#3673]
- Speed up checked list reads and builtin list iteration with both
  backends. Direct loops over a list inline each iterator step while
  preserving negative indices, bounds errors, and changes made to the list
  during iteration. Named and generic iterators retain normal dispatch.
  [#3657] [#3661]
- Speed up list repetition, reversal, appending, and sorting with Zig
  implementations of lists and timsort. Repetition copies progressively
  larger blocks, and sorting remains stable. Formatting a list no longer
  writes past a temporary array when an element's `repr` appends to the
  list. [#3668]
- Speed up `flatdict` lookups, iteration, and formatting with a Zig
  implementation, preserving table order and serialized data. [#3658]
- Make repeated `reconnect()` calls on TCP and TLS connections start only
  the latest requested connection, preventing leaked TCP connections and
  lost TLS writes. A later `close()`, or `abort()` for TCP, cancels a pending
  reconnect. [#3656]
- Initialize libxml2 before workers begin parsing with `std.xml` under the
  default Zig backend, preventing concurrent first parses from racing
  during initialization. [#3671]
- Speed up string formatting, `repr`, `ascii`, joins, and bytearray appends
  and iteration while completing the Zig implementations of `str`, `bytes`,
  and `bytearray`. `chr` now rejects large negative integers with
  `ValueError` instead of truncating them to a valid code point; for
  example, `chr(-4294967231)` no longer returns `"A"`. [#3670]
- Return complete IPv6 addresses from DNS lookups, including addresses
  with all 39 characters. Report a failed TLS write once and detach the
  closed connection from its actor. Programs using `net` now link for
  `x86_64-windows-gnu`. [#3655]
- Make `std.random.randint(min, max)` draw uniformly from `[min, max)`
  using the same generator as `env.random`, including ranges wider than a
  signed 64-bit integer can hold. Empty or reversed ranges now raise
  `ValueError` instead of dividing by zero. [#3655]
- Speed up file reads and JSON and XML encoding while moving base and
  standard-library native extensions to Zig. The ports also cover logging,
  networking, time, testing, codecs, compression, cryptographic helpers,
  regular expressions, and terminal support. [#3655]
- Speed up `array` iteration and integer element access, `bitarray` indexing
  and logical operations, and `bitset` set operations. These builtins now
  use Zig implementations with hot native operations kept inline. [#3641]
- Speed up dictionary and set operations, scalar hashing, and tuple
  comparisons with Zig implementations of builtin functions, hashing, and
  protocol witnesses. Existing hashes and iteration order are preserved.
  [#3636]
- Speed up decimal formatting of `bigint` values and reduce its temporary
  allocations. Converting an infinite float to `bigint` now clamps to signed
  64-bit limits, and NaN converts to zero, instead of trapping in debug
  builds. [#3638]
- Make `freeze()` copy lists, dictionaries, and sets into independent
  `ilist`, `idict`, and `iset` values. The source and its aliases remain
  usable; later mutations cannot change the frozen collection or invalidate
  its slices and iterators. Freezing now takes time proportional to the
  collection's size instead of converting it in place. [#3613]
- Speed up list slicing by copying elements directly into the result,
  using a single bulk copy for contiguous slices instead of appending each
  element separately. [#3614]
- Speed up parsing strings as floats while moving the `float`, `bool`,
  `complex`, `range`, and `slice` builtins to Zig. Float truncation, floor,
  and ceiling clamp results to signed 64-bit limits and return zero for
  NaN; slice deserialization preserves all 64 bits of each component on
  Windows. [#3625]
- Raise `ValueError` when an `idict` or `iset` exhausts its 32-bit entry
  positions, fixing an incorrectly constructed `IndexError` that could read
  beyond the exception when displayed. [#3623]
- Iterate `range` values correctly when the distance between start and stop
  exceeds the signed 64-bit limit, including a step of `-9223372036854775808`.
  Such ranges no longer appear empty or yield values in the wrong direction.
  [#3629]
- Raise `IndexError` for writes to empty integer and float arrays through
  generic functions, instead of trapping on a null buffer in debug and
  `--safe` builds. [#3654]

### Runtime
- Shorten garbage-collection pauses by letting idle marker threads help
  walk thread-local free lists before scanning stacks. The existing
  `gc_bytes_per_marker` setting also controls how many threads join this
  walk; small walks stay on the collecting thread. [#3632]
- Reduce garbage-collector marking overhead for objects with one to seven
  leading pointer fields followed by scalars. Their allocation kind
  identifies the pointer words directly, avoiding a class-descriptor lookup
  for each object marked. [#3619]
- Allocate bytearrays, lists, dictionaries, sets, `flatdict` objects, and
  their iterators using pointer-count allocation kinds. Length, capacity,
  and element-count fields no longer retain unrelated objects whose
  addresses match those numbers. [#3639] [#3643]
- Deserialize complex numbers, including those nested in collections,
  without crashing on an unregistered class. [#3633]
- Move exception formatting, class registration, function and closure
  support, serialization, and core tuple, None, pointer, cell, and iterator
  helpers to Zig, preserving Acton behavior and serialized formats. Port
  environment services, runtime statistics, and process support too.
  [#3630] [#3634] [#3640] [#3642] [#3655]

### Packages & Distribution
- Date Debian packages with their build time so upgrades replace source
  timestamps as well as file contents. This prevents Zig from reusing stale
  compiled base code when an updated source file keeps the same size.
  [#3620]

### Documentation
- Document sized matrices, shared views, and multiplication in `std.linalg`,
  including automatic SME selection on supported Macs, the portable
  fallback, and `--c-codegen`. Explain list reservations and their memory
  and garbage-collection costs. [#3665] [#3672] [#3676]
- Show source type parameters and annotations consistently in HTML,
  Markdown, and terminal API documentation, filling gaps with inferred
  types. HTML highlights uses of a generic parameter and shows its
  constraints on hover or keyboard focus; compatible terminals use the
  HTML light or dark palette while honoring `NO_COLOR`. [#3647]
- Preserve the relative indentation of docstring examples when parsing,
  printing, and rendering documentation. Add descriptions and examples for
  builtin functions, classes, and protocols, and render HTML paragraphs,
  lists, and code blocks without losing their layout. [#3649] [#3650]
- Document how to write Zig code in base, including shared C declarations,
  automatic layout checks, allocation, and exception handling. Update the
  memory guide for pointer-count allocation kinds, including mutable
  collections. Explain pointer-field checks and how shared closure fields
  and protocol witnesses are checked against C headers. Cover Zig extensions
  outside base, their build dependencies, and native I/O resource lifetimes.
  [#3619] [#3624] [#3625] [#3630] [#3634] [#3636] [#3639] [#3643] [#3645] [#3655]
- Describe the struct and method organization of builtin and generated Zig
  types, native class layout checks, the default Zig backend and C fallback,
  and how generic numerical functions select specialized implementations.
  Cover generic list and scalar loops, array protocol constraints, and
  unboxed list elements and dictionary keys.
  [#3658] [#3659] [#3660] [#3663] [#3664] [#3673] [#3676] [#3679]
- Describe parallel free-list walks and their use of `gc_bytes_per_marker`
  and `GC_BYTES_PER_MARKER` in the build-options guide. [#3632]

### Testing & CI
- Run the automatic program tests with the default Zig backend, and also
  with `--c-codegen` on macOS arm64 and Linux x86_64. Add C/Zig output
  comparisons, backend-switching and native layout checks, and coverage of
  optimized numerical loops, generic specialization and fallback, list
  mutation during iteration, numeric list storage and reservations, integer
  dictionary keys, sized matrix operations and mismatches, and generated
  Zig syntax.
  [#3646] [#3653] [#3657] [#3659] [#3661] [#3662] [#3663] [#3664] [#3665]
  [#3668] [#3669] [#3673] [#3676] [#3679]
- Cover Zig extension dependencies, documentation signatures and project
  imports, file operations, JSON formatting, random range boundaries, long
  IPv6 addresses, and cancellation of pending reconnects.
  [#3645] [#3647] [#3648] [#3650] [#3655] [#3656]
- Cover formatting long string nodes with zero or limited precision and
  rejecting negative Unicode code points outside the 32-bit range. [#3670]
- Reuse the user's Zig caches in tests that isolate their home directory,
  avoiding repeated compilation of base and the bundled C libraries.
  [#3618]
- Reduce copying in the immutable-list tests and reuse existing static
  builds in shared-library tests, shortening runs with the write-barrier
  checker. Wait for the child process's exception before exiting in the
  string-node test, fixing an intermittent empty-stderr failure.
  [#3628] [#3635] [#3637]
- Cover native exception formatting and `finally` control flow, shared and
  cyclic serialized objects, malformed serialized rows, complex-number
  round trips, ranges at 64-bit limits, and mutable collection allocation
  kinds. [#3629] [#3630] [#3633] [#3634] [#3639]

### Compatibility Notes
- Remove `--zig-codegen` and the earlier experimental `--loop-backend=zig`
  option: Zig is now the default for the whole program, including optimized
  numerical loops. Use the temporary `--c-codegen` fallback when C output
  is needed. [#3653] [#3664]
- With the default Zig backend, native class layouts must be defined in
  Acton or the module's `.ext.zig`; move layouts from `.ext.c` or build with
  `--c-codegen`. A struct in `.ext.zig` must keep the declared Acton
  attributes before private fields; such classes cannot be subclassed.
  Functions and methods in `.ext.c` remain supported. [#3646] [#3659] [#3664]
- Debuggers and backtraces show generated Zig files and lines. Inlined
  runtime helpers omit their own debug information; use the caller's
  generated-module location when stepping through them. [#3646] [#3664] [#3667]
- Debug programs on supported native targets need the cached `libActon` at
  runtime. Rebuild them after clearing the cache, or use `--static` before
  copying a program on its own. `--safe`, `--fast`, and `--small` builds,
  and debug builds for musl, Windows, or another OS or architecture, still
  embed base. [#3626]
- C extensions: builtin containers, runtime messages, and generated instance
  structs have reordered fields, as does the `act_chunks` string cursor.
  Regenerate C sources and rebuild native extensions against the matching
  headers. Update positional struct initializers and code that assumes
  field offsets. Constructor arguments and serialized attributes retain
  their source order. [#3614] [#3616] [#3670]
- Native extensions: numeric lists can contain raw values instead of boxed
  pointers. Use `B_list_at` and `B_list_capacity` in C, or `List.at` and
  `List.room` in Zig, instead of reading slots or capacity directly. Direct
  pointer-slot access requires a known boxed list. [#3676]
- Native extensions: internal string helpers including `toB_bytearray`,
  `fromB_bytearray`, and `str_raise_index_error` are no longer provided.
  Update native code against the current string headers. [#3670]
- Native extensions: the internal file-serialization helpers
  `$write_serialized`, `$read_serialized`, `$serialize_file`, and
  `$deserialize_file`, the `$ROWLISTHEADER` type, and the `B_HashableD_WORD`
  declarations are no longer provided. [#3634]
- Native extensions: use `toB_bigint()` instead of accessing the removed
  `B_bigint_strs` array. The shared `bigint` values 0 to 255 are now read-only.
  [#3638]
- Native extensions: the internal `$TableG_new`, `$TableG_init_classes`,
  `acton_gc_entries_descriptor`, `acton_gc_hash_key_value`, `B_flatdict_bool`,
  and `B_flatdict_tableG_classes` symbols are removed. `B_list_base` now
  aliases `B_list`; use `struct B_list` instead of `struct B_list_base`.
  The internal `B_list_base_str`, `B_IteratorD_listG_new`, and `B_tim_sort`
  entry points are no longer provided. [#3658] [#3668]
- Native extensions: the internal `zig_crypto_*` bridge entry points and
  `zig_env_random_fill` are removed. The `zig_hash_wyhash_*` family retains
  only `zig_hash_wyhash_update`; use Acton's public library APIs for these
  operations. [#3655]
- Commands run by a Zig dependency's build script without an explicit
  working directory now run in `out/zig`. Set the directory explicitly if
  the command needs files relative to the project root. [#3618]

## [0.33.0] - 2026-12-24

Actors now support inheritance. A child actor gets its parent's state and
methods and can override them, and an abstract parent can leave some of them
for its children to fill in. Actors can implement protocols and be checked with
`isinstance`, and `@final` closes a class or an actor to inheritance.

Acton 0.31 introduced immutable collections, which enable a more functional
style of programming. Now they are fast and efficient too. A change to an
`ilist`, `idict` or `iset` makes a new value that shares storage with the old
one instead of copying it, and `str` and `bytes` work the same way. On an Apple
M4 Pro, replacing one entry of an `idict` with 100,000 entries went from 3.7 ms
to about 100 ns, 35,000 times faster, and slicing and joining large strings are
more than 1,000 times faster. Update an `idict` or `iset` with `|`, `-`, `&` and
`^`, and an `ilist` with `+` and slices.

Acton now turns ordinary numerical loops into vector and matrix instructions.
Write a matrix product as three nested loops over `array[float]` or a dense
`matrix[float]`, and the compiler checks bounds once before the loop and
reorders it so the C compiler can compute independent sums side by side with
SIMD instructions. With the experimental Zig backend (`--loop-backend=zig`) and
`std.math.fma`, Apple silicon with SME runs the product on its matrix unit. On
an Apple M4, a product of two 1,500 × 1,500 matrices runs at 428 billion
floating-point operations a second on one thread, a little faster than Apple's
own Accelerate library. Without these optimizations the same Acton program took
12.89 seconds; it now takes 25 ms, about 500 times faster. Each sum still adds
its terms in the written order, so the results match the plain loop. Arithmetic
on `FixedArray[8, float]` uses SIMD instructions directly, and array lengths can
be part of a type, as in `FixedArray[3, float]`, so the compiler rejects arrays
of mismatched length.

Printing and truth tests are now ordinary protocols, `Show` and `Bool`. A type
supplies its own through an `extension`, and `str()`, f-strings, `print()` and
conditions use it. The compiler picks the implementation from the static type,
so builtin types format and test truth through direct native calls.

Much of `dict`, `idict`, `ilist`, `set`, `iset`, the fixed-width integers and
text search moved from C to Zig, and most of it is faster. New builtins are
`flatdict`, a mapping without a fixed order, and `cptr`, a C pointer that C
extensions keep in Acton values. The garbage collector now knows from an
object's type which fields are pointers, so it scans less, and an integer field
that happens to look like an address no longer keeps dead objects in memory.
Optional scalars such as `?int` no longer need a box.

Generators are new: `acton build <name>` runs a file generator named in
`Build.act`, such as one that runs `npm`, and a derived module can embed the
files it produces. Ordinary builds never run generators, so a fresh clone
builds without their tools. In watch mode and in your editor, a new edit now
interrupts a long type check instead of waiting for it to finish. Debug
programs and tests run faster, because base and the bundled C libraries are
built optimized.

### Language
- Express array lengths and other nonnegative dimensions in types, such as
  `FixedArray[3, float]`. Shared length parameters let generic functions
  reject mismatched inputs at compile time. The compiler infers lengths
  from arguments and expected result types; `length[N]()` reads a length
  parameter as an `int`. Length-generic functions share one compiled body
  across lengths and modules. [#3529]
- Prevent inheritance from a class or actor by placing `@final` before its
  declaration. A final type can still inherit from an open parent; the
  decorator applies only to classes and actors. [#3567]
- Customize value formatting and truth tests through builtin `Show` and
  `Bool` protocols. Conversions, f-strings, `print()`, and conditions use the
  selected implementation. Rendering containers, tuples, and optional values
  preserves element formatting, including through variadic wrappers.
  Subclasses inherit defaults or explicit ancestor extensions. Non-boolean
  `and`/`or` still short-circuit and return an operand. [#3449]
- Inherit actor state and methods from a single parent with
  `actor Child(x: int) < Parent(x):`. Parent initialization runs on the same
  actor before the child's bindings. Inherited methods dispatch to child
  overrides; `Parent.method(...)` calls an ancestor implementation on the
  current actor without an explicit `self`. Omit the constructor parameter
  list to declare an abstract actor, which can provide defaults and require
  members that concrete descendants must implement. Parent constructor
  parameters do not enter the child's scope. The builtin `Actor` type can
  hold any actor and supplies the default no-op startup. [#3484] [#3497]
- Keep declared actor attributes even when no method reads them, including
  private attributes inherited by child actors. Attributes follow their first
  declaration in the actor body, including signatures initialized later.
  Constructor parameters retain their private scope. [#3575]
- Share initialized constants and mutable state through abstract actors,
  including actors with constructor parameters and abstract actors that inherit
  concrete parents. Initialization runs for each descendant instance in
  ancestor-first order. An actor with required members left unimplemented
  remains abstract even with a constructor parameter list and cannot be
  instantiated or selected as the program's root. [#3531]
- Implement protocols for actor types with explicit `extension` declarations.
  Generic code can use their public methods, protocol defaults, and action
  callbacks while preserving actor state privacy and effect restrictions.
  Use actor types, including abstract ancestors, in `isinstance` checks and
  conditions that narrow a value's type. Protocols remain unsupported as
  `isinstance` targets. [#3501]
- Initialize actor members from constructor parameters with the same name,
  such as `name = name` or `var name = name`. The initializer reads the
  parameter; later initializers and methods use the member. These bindings
  can implement inherited abstract requirements. [#3520]
- Reject parameters and other new bindings that shadow an actor's mutable
  state, including inherited state. Rename colliding method or lambda
  parameters, comprehension variables, exception aliases, and local
  declarations. Assignments to existing state and shadowing of constructor
  parameters or local variables remain valid. [#3535]
- Pass `com` actor factories through constructor parameters whose types are
  inferred without spurious pure-effect errors. Actor interfaces preserve
  explicit method effects and inherited effects on overrides, including pure
  methods imported from other modules. [#3519]
- Write defaults in function type annotations, such as
  `f: (int = 3) -> int` or `f: (x: int = 3) -> int`, and call `f()`.
  Printed signatures can be used as source, and callbacks, callable aliases,
  and returned functions retain declared defaults. Defaults keep names from
  their declaration scope across modules and cached builds. Class and actor
  overrides retain inherited defaults unless they replace them; calls use
  the receiver's static type to select the default. [#3524]
- Keep C pointers in Acton values with the builtin `cptr` type, or `?cptr`
  when the pointer may be absent. Only modules with C extensions can name
  these types; other modules can store, pass, and compare values received
  from them. C code sees a raw `void *`, with `NULL` for `None`. A pointer
  into garbage-collected memory keeps that memory alive, including in
  containers, generic code, and messages. The type supplies address equality
  but no arithmetic, integer conversion, hashing, or ordering. [#3509]
- Deliver results from action lambdas such as
  `f: action() -> int = lambda: 42` correctly instead of leaving callers
  waiting. Allow action lambdas to call actor methods with multiple pure
  argument computations without spurious effect errors. [#3474] [#3477]
- Reject construction of a class whose body is `NotImplemented` unless it
  declares or inherits an initializer. The compiler no longer treats an
  abstract `__init__` as implemented merely because other methods are
  supplied in C. [#3505]
- Assign comparison results directly, as in `x = a == b`. The compiler
  now infers `bool` instead of misreading `==` as chained assignments and
  reporting incompatible types. Standalone comparisons such as `a == 1`
  now give a syntax error. [#3514]
- Bind chained assignment targets from left to right, unpacking each before
  moving to the next while evaluating the right-hand expression once.
  If unpacking fails, earlier bindings take effect and later targets remain
  untouched. [#3575]

### Compiler & Build
- Speed up ordinary numerical loops over `array[float]`, including pointwise
  arithmetic, matrix products, squared distances, and convolutions. Recognized
  loops check bounds and fetch storage pointers once; this also covers
  strided nested loops, triangular bounds, and clipped convolution ranges.
  Independent sums can advance together so the C compiler can vectorize
  them, transposing a reused dense input when worthwhile. Each sum keeps
  its original term order. Ordinary multiplication and addition round
  separately; explicit `std.math.fma` updates also qualify, rounding once
  per update. Runtime guards retain the original checked loops when needed,
  preserving partial writes before `IndexError`. Pointwise loops also accept
  `float` coefficients that stay constant throughout the loop, such as a
  scaled vector addition. [#3576] [#3579] [#3584]
- Multiply dense `matrix[float]` values using ordinary loops with `a[i, k]`
  indexing and get the same optimized kernels as flat float arrays. Dense
  initialization loops also avoid per-element indexing overhead. Layout,
  bounds, and alias checks preserve checked behavior for unsupported cases,
  including views and overridden indexing. [#3590]
- Optimize repeated passes over fixed-width rows using counted `for`
  loops in `array[float]` and dense `matrix[float]`, including in-place
  pairwise updates. Bounds and storage checks run before the outer loop;
  updates keep their original order, and unsupported layouts or invalid
  bounds use the checked loops. [#3596]
- Try an experimental Zig backend for supported numerical loops with
  `acton build --fast --loop-backend=zig`; the option also works with
  `acton run` and single-file compilation. C remains the default. Dense
  matrix products and pairwise squared distances use vectorized sums and
  cache tiling; panel transposition handles inputs whose full transpose
  would exceed the 8 MiB workspace limit. Dot products and row-major
  matrix-vector products also qualify; matrix-vector kernels vectorize
  independent rows. Each sum preserves accumulation order and the requested
  rounding, with checked fallbacks for unsupported layouts, aliasing, short
  buffers, or unavailable workspace. [#3579] [#3581] [#3588]
- Accelerate eligible dense matrix products with explicit `std.math.fma`
  using Arm's Scalable Matrix Extension (SME) on supported Apple silicon
  running macOS with the Zig loop backend. Products start their sums at
  `0.0` and retain term order. Unsupported hardware, unsuitable thread state,
  or unavailable workspace selects portable Zig before writing any output. Set
  `ACTON_SME=off` to force portable execution or `ACTON_SME=trace` to inspect
  dispatch on macOS arm64. [#3585]
- Put small native wrappers in optional `<module>.ext.h` files so importing
  modules can inline them without link-time optimization. Incremental builds
  and watch mode track header additions, edits, and removals, updating
  callers as needed. [#3580]
- Speed up arithmetic on `FixedArray[8, float]` with unboxed SIMD operations
  when the compiler knows the concrete type and arithmetic implementation.
  Recognized loads and stores of eight consecutive floats in `array[float]`
  check the span once. Eligible loops over float fixed arrays also reuse
  backing-storage lookups while retaining checked indexing and a fallback
  for unsupported layouts. [#3529]
- Report native build failures with Zig's diagnostics and exit code instead
  of an internal compiler error. Invalid `build_options` in `Build.act`
  report the option and accepted values, with suggestions for misspelled
  names. Routine builder debug output no longer obscures errors. [#3564]
- Preserve correct method dispatch when an imported actor ancestor has
  private `proc` methods. Generic actor method callbacks retain their type
  arguments and protocol implementations. [#3568]
- Keep inherited actor layouts consistent across modules and cached builds,
  including captured constructor values and protocol implementations used by
  methods. Native-backed actors keep compiler-generated initialization
  temporaries local instead of adding them to their fields. [#3575]
- Evaluate `str` and `bytes` literals without allocating. Identical literals
  share immutable storage within each module, reducing allocation in code
  that repeatedly uses literal values. [#3561]
- Avoid boxing scalar and optional scalar values for `isinstance` checks
  when their types determine the result. For example, `isinstance(x, int)`
  on a `?int` only checks whether it is present. [#3492]
- Link Acton programs, libraries and `actondb` without libc++. Acton itself
  has no C++ code since the `snappy` module was removed, so Zig no longer
  builds libc++ and libc++abi for every new build configuration. A Zig
  dependency with C++ code still gets libc++, because its `build.zig` asks
  for libc++ to compile its own library. [#3515]
- Upgrade the bundled Zig toolchain to `0.18.0-dev.1240+acton.7`. It fixes
  builds of projects with 19 to 24 packages, which could fail with
  "evaluation exceeded 1200 backwards branches", depending on where Acton and
  the project are installed. Zig's build runner sorts the packages of a build
  at compile time, and the branch quota for that sort was too small. It also
  fixes `acton build --fast` for Windows, which failed to link because
  symbols of Zig's own libc, such as `wmemcpy`, were left undefined. Zig now
  builds that libc for Windows without link-time optimization. Programs now
  use Zig's new `memcmp` and `bcmp` on every target. They compare many bytes
  per instruction and need no loop up to 256 bytes. Before, `bcmp`, and
  `memcmp` with musl, compared one byte at a time, and glibc, macOS and
  Windows programs used the C library's `memcmp`.
  [#3545] [#3547] [#3551] [#3577]
- Run debug programs and tests faster by compiling Acton's base library
  and bundled C libraries, including the garbage collector, with
  `ReleaseSafe` optimization. Debug builds disable link-time optimization
  for these libraries, reducing repeated link work on Linux and Windows.
  Application code remains unoptimized; use `--debug-all` to leave base and
  the C libraries unoptimized too when stepping through them in a debugger.
  [#3546] [#3553] [#3592] [#3597]
- Speed up numeric code using `array[float]` and `std.math.sqrt`. Float
  array reads and writes can be inlined, and direct `sqrt` calls avoid the
  library wrapper. Recognized fixed-stride loops over complete rows of an
  array can check bounds once before the loop instead of for every access;
  other cases keep checked indexing and `IndexError` behavior. [#3523]
- Prevent internal compiler crashes when calling values whose function type
  is named by a type alias. [#3524]
- Rebuild the compiler when its Haskell boot interfaces (`.hs-boot`) change,
  preventing stale compiler executables during source development. [#3524]
- Fix crashes and incorrect method dispatch when inheriting an actor from
  another module whose initializers use list, set, or dict comprehensions.
  Comprehensions in parent-constructor arguments, lambdas, and generic code
  keep their enclosing variables and protocol implementations. Loop and
  comprehension bindings can shadow actor constants without overwriting
  them, including in inherited methods. [#3513] [#3531]
- Generate only the derived modules that a build needs. Single-file builds
  run the entries reached through imports; dependency entries that nothing
  imports do not run or check their input paths. Full-project builds still
  run every entry of their own project. Imports from newly generated modules
  and generator functions also bring needed dependency modules up to date.
  [#3498]
- Reduce allocation for optional scalar fields, locals, and concrete
  constructor arguments by storing their values directly instead of allocating
  scalar boxes. This covers `?int`, `?float`, `?bool`, and optional fixed-width
  integers. Object fields share presence bits, keeping `None` distinct from
  zero and `False`. Generic storage, closure captures, native-backed fields,
  and ordinary function and protocol arguments and results retain their boxed
  representation; serialization keeps its existing format. [#3470]
- Recheck unchanged modules when adding or removing local modules or
  dependencies changes which module an import names. Avoid recompiling
  explicit dependency imports such as `yang.lib` on every build when a local
  `yang` module exists alongside them. Report missing imports at the import
  instead of failing later during native compilation. Cached module
  interfaces are rebuilt once to record imports as written. [#3488]
- Explain why `acton build --verbose` recompiles a module instead of reusing
  its cached module interface (`.tydb`). Distinguish missing or unreadable
  caches, compiler changes, embedded-file problems, source changes, and
  imports that now resolve to another module. [#3461]
- Prevent incorrect runtime type checks and crashes in optimized builds by
  disabling strict-aliasing assumptions for generated C, the runtime, native
  implementations, and the database backend. [#3481]
- Reduce generated closure code by removing redundant invocation methods and
  forwarding adapters. [#3475]
- Use direct native calls for formatting and truth tests on concrete builtin
  types while preserving supplied `Show` and `Bool` implementations in
  generic code. [#3449]

### CLI & Project Workflow
- Show final classes and actors, actor members, and inferred member and
  parameter types in `acton doc`. Terminal, Markdown, and HTML output now
  show the same generics. Handle `**kwargs` parameters without crashing and
  resolve member types in their own scope instead of confusing them with
  module-level definitions of the same name. [#3586]
- Compile and run standalone programs with `acton run hello.act args...`,
  including source files without a `.act` extension. Build products stay in
  a private temporary directory and are removed after the program exits or
  compilation fails. Arguments after the source file, including `--help`,
  pass to the program unchanged, and its output and exit status pass through
  to the caller. Programs keep the caller's working directory, can import
  sibling `.act` modules, and ignore a surrounding project's `Build.act`.
  `runacton` shebang scripts use the same behavior and no longer leave an
  executable beside the source; use `acton hello.act` to keep one. [#3525]
- Run named file generators with `acton build webui`, using a `generators`
  table in `Build.act` to name an actor, inputs, and outputs. The actor can
  run tools such as `npm` and produce committed assets for a derived module
  to embed. Ordinary builds never run generators, so a clone uses those
  assets without needing the generator's tools. Help and shell completion
  list the available names. Requested generators run in input/output
  dependency order, stop on failure, and check that declared output paths
  contain files. [#3510]
- Restart watch builds promptly after an edit by cancelling superseded
  parsing and type checking, including long checks that previously blocked
  later builds. Cancellation and Ctrl-C pass through compiler and CLI
  error handlers, release project and dependency locks, and remove
  temporary downloaded archives. SIGTERM stops `acton run` and watch mode
  with exit status 143 instead of being treated as a build failure.
  [#3441] [#3543] [#3549]
- Cancel the current input's parsing, compilation, or execution with Ctrl-C
  in `acton repl`, returning to the prompt with the previous session intact
  instead of reporting `Interrupt` as an error. [#3557]
- Avoid full watch builds for events on unchanged `Build.act` files in the
  project or local dependencies. Build and test watches also report unexpected
  failures, such as being unable to start Zig, instead of silently waiting
  for another change. Failed changes remain pending for the next build.
  [#3493] [#3462]
- Remove the `--cpedantic` flag. Every build with it failed in `zig build`
  with `invalid option: "cpedantic"`. [#3559]

### Editor & LSP
- Keep language-server diagnostics responsive during long type checks by
  cancelling superseded parsing and checking work when an edit arrives.
  Show unexpected compilation failures instead of silently ending the
  progress report. Cancelling parser warm-up no longer causes every
  later parse in the process to fail. Report compiler stack overflows in
  watch and language-server builds instead of treating them as cancelled work.
  End progress indicators when work is cancelled, including cancellation
  while a progress report starts or finishes. [#3441] [#3543] [#3549] [#3557]

### Standard Library
- Update immutable dictionaries with `|`, `-`, `&`, and `^`. Union uses
  right-hand values for shared keys; difference and intersection compare
  keys only, and `^` keeps keys present in just one operand. For example,
  `d | idict([(key, value)])` sets an entry while preserving `d`. Augmented
  assignments also produce a new `idict`; replaced keys keep their place
  and new keys come last. Small updates to large mappings share storage,
  and comparisons of related versions skip shared parts. Lookups in an
  updated mapping can be slower, and shared tables retain replaced or
  deleted values. Use `idict(d.items())` to make an independent flat copy;
  long update sequences also rebuild the table periodically. [#3607]
- Copy complete `dict` or `idict` item iterators with `dict(d.items())`
  or `idict(d.items())` without hashing their keys again. Partly consumed
  iterators still copy only the remaining entries. [#3607]
- Build and edit long immutable lists with `+` and slices without copying
  every element. Large `ilist` values share storage through views and trees,
  making repeated appends, replacements, insertions, and deletions cheaper.
  For example, `xs[:i] + ilist([v]) + xs[i+1:]` replaces an element while
  preserving `xs`. Tree indexing can be slower; `ilist(xs)` makes a flat
  copy of a view or tree, restoring direct indexing and releasing storage
  retained outside a slice. Serialization now preserves immutable lists and
  the position of their iterators. [#3601]
- Update immutable sets with `|`, `-`, `&`, and `^` without copying their
  hash table. A new `iset` shares the table and records its changes beside
  it: on an Apple M4 Pro, adding or removing one element of an `iset` of
  100,000 elements takes about 120 ns instead of about 165 µs, and comparing two
  versions of one set skips their shared parts. Lookups in a changed `iset`
  can be slower, and it gives its new elements last when iterated. Equal
  sets still have equal hashes, and `freeze()` still turns a `set` into an
  `iset` without copying. [#3611]
- Speed up many `dict`, `idict`, and `ilist` operations by moving their
  implementation from C to Zig. Behavior, C layouts, and the serialized
  format are unchanged. On an Apple M4 Pro, inserting `str` keys into a `dict`
  takes 9% to 17% less time, looping over the values of a large `dict` about
  30% less, and concatenating or changing a large `ilist` 30% to 38% less.
  Loops over dictionaries of about ten entries can be slightly slower on
  macOS. On arm64 Linux, small `dict` literals, short runs of inserts, loops
  over `ilist` trees, and large `dict(d.items())` copies can be slower.
  [#3609]
- Move `set` and `iset` from C to Zig as well. Most `set` operations take the
  same time or less, and copying a set with `set(s)` is 7 to 15 times faster.
  Adding an element that a large set already has takes about 1 ns more, and
  changing or looping over an `iset` of ten or fewer elements a few
  nanoseconds more. [#3611]
- Build large `str` and `bytes` values without repeatedly copying the
  accumulated result. Concatenation, `join`, and repetition can share balanced
  trees of chunks, and large contiguous slices share their source storage.
  Iteration, comparison, hashing, and supported searches read chunks directly;
  operations needing contiguous storage copy them first and can be slower.
  A retained slice can keep a larger value alive; use `str(slice)` or
  `bytes(slice)` to obtain independent storage. Prefetch upcoming chunks
  when traversing trees of at least 8 MiB, speeding up comparisons, hashes,
  and copies of large values. [#3589] [#3600]
- Inline `std.math` wrappers across modules without link-time optimization,
  including `sqrt` and `fma`, while preserving the existing API, exponent
  checks, and floating-point rounding. [#3580]
- Compute `x * y + z` with a single rounding using `std.math.fma(x, y, z)`.
  Ordinary multiplication and addition round separately,
  including in `--fast` builds. [#3574]
- Use `std.fixedarray.FixedArray[N, A]` for arrays with immutable slots and
  a length in their type. Construct zero-filled arrays, fill them with a
  value, or copy exactly `N` elements with `from_iterable`, which raises
  `ValueError` on a length mismatch. Arrays support checked indexing,
  iteration, equality, serialization, and pointwise `+`, `-`, and `*` with
  suitable element types. Float arrays also provide `dot`, and
  `FixedArray[8, float]` supports pointwise division. [#3529]
- Write byte buffers of 4 GiB or more to files, child-process stdin, TCP,
  and TLS without silently truncating them or leaving file writes in an
  endless loop. Writes use pieces of at most 1 GiB. Oversized UDP datagrams
  fail instead of sending a truncated prefix. [#3194]
- Make fixed-width integer operations agree in generic and concrete code.
  `//`, `%`, and `divmod` raise `ZeroDivisionError` for a zero divisor;
  dividing the minimum signed value by `-1` wraps to that value instead of
  trapping, with remainder zero. Negative exponents raise `ValueError`.
  Augmented `**=`, `//=`, and `%=` use the same checks, and `**=` now compiles
  correctly. Generic `round` handles the minimum signed value without
  recursing forever; generic shifts by the type's width or more produce
  zero or the sign fill. The types now share a Zig implementation.
  [#3555] [#3558]
- Speed up text searches, character indexing, UTF-8 decoding, single-byte
  counting, ASCII case conversion, and hexadecimal conversion across
  `str`, `bytes`, and `bytearray` with shared Zig implementations and
  vectorized loops. Repeated-match `count`, `replace`, and `split` calls
  reuse their search setup, as does triple-quote detection in string
  `repr()`. Searches with an end before the start no longer match even empty
  patterns. Some short repetitions and byte slices can be slower because
  native link-time optimization cannot inline the Zig methods into generated
  C. [#3527] [#3546]
- Raise `KeyError` instead of `ValueError` when `index` or `rindex` on
  `str`, `bytes`, or `bytearray` finds no substring. The exception carries
  the missing substring as its key. Update exception handlers accordingly;
  `find` and `rfind` still return `-1`. [#3542]
- Format `u8` and `u1` values as decimal numbers in `str()`, `repr()`,
  and interpolated strings, matching other integer types. For example,
  `str(u8(65))` returns `"65"` instead of `"A"`, and `u8` values above
  127 no longer fail UTF-8 validation when formatted. [#3541]
- Reduce string memory use by allocating exactly the UTF-8 byte length,
  without an extra NUL terminator. The serialized string format remains
  unchanged. [#3539]
- Reduce allocation when catching failed lookups and indexing in builtin
  containers by reusing constant error messages. Out-of-range `bytes`
  indexing now names `bytes` in its `IndexError` message. [#3560] [#3562]
- Use builtin `flatdict[K, V]` for a mutable mapping without insertion-order
  guarantees. It supports the usual mapping operations, key, value, and item
  iterators, and serialization of maps and iterators. Call `reserve(n)` to
  preallocate room for at least `n` live entries; deletion retains that
  reserved capacity. [#3518]
- Preallocate ordered dictionaries with `dict.reserve(n)`, preserving the
  order of existing entries and reclaiming deleted slots when needed.
  Dictionary insertions and deletions also avoid repeated table probes, and
  `int` and `u64` keys use faster hashing on supported targets without
  changing their hash values. [#3518]
- Avoid length truncation and memory corruption in large `list` and `ilist`
  operations by keeping lengths, capacities, and positions at 64 bits.
  Repetition, concatenation, and growth reject results longer than
  `2**60 - 1` elements with `ValueError`. [#3536]
- Interpret `list.index` start and stop positions as in slices: negative
  positions count from the end, and searches are limited to the list's
  bounds. For example, `[1, 2, 3].index(2, 0, -1)` returns `1`. A search
  that finds nothing raises `KeyError`, including empty ranges that
  previously gave `ValueError`. [#3540]
- Fix dictionary lookups on 64-bit Windows by preserving full 64-bit hashes,
  so equal but separately allocated keys find existing entries. Keep
  `std.random.randint` bounds at 64 bits too, avoiding truncation of values
  such as `2**40`. [#3537]
- Report embedded NUL bytes in process command arguments, working directories,
  and environment variables through the existing error callback instead of
  silently using the prefix before the NUL. Networking does the same for
  addresses, DNS names, TLS server names, and ALPN protocol names, using its
  error or listen callback; `net.is_ipv4()` and `net.is_ipv6()` return `False`
  for such addresses. [#3530]
- Preserve embedded NUL bytes in custom element representations when
  formatting `ilist`, `idict`, and `iset` with `str()` or `repr()`. Native
  string readers also respect the recorded byte length during numeric
  conversion, line splitting, and XML decoding. [#3533]
- Start a child process on the program's own stdin, stdout or stderr with
  `inherit_stdin`, `inherit_stdout` and `inherit_stderr` on
  `env.process.spawn` and `env.process.run`. A command that a generator
  runs, such as `npm`, then prints as it runs, in colour on a terminal, and
  can ask questions. Without them a child gets pipes, as before. [#3516] [#3599]
  For each inherited output stream, `spawn` calls its callback with `None`
  after startup, always before `on_exit`, and `run` passes `b""` to its exit
  callback. With inherited stdin, `write()` and `done_writing()` do nothing.
- Listen on all host addresses by passing `""` to `net.TCPListener`,
  `net.TLSListener`, or `net.UDPListener`. A single listener accepts IPv4
  and IPv6, falling back to IPv4 on hosts without IPv6. On macOS, port `0`
  with `""` or `"::"` now avoids ports already held by IPv4 listeners, so
  IPv4 traffic reaches the intended UDP, TCP, or TLS listener.
  [#3522] [#3591] [#3598]
- Treat empty writes on `net.TLSConnection` and `net.TLSListenConnection`
  as no-ops instead of reporting "software caused connection abort" through
  `on_error`, including when other writes are queued. [#3554]
- Read the client's address and port from `remote_address` and `remote_port`
  on `std.http.Request` in HTTP and HTTPS handlers. Request equality includes
  both fields. Calls to `Request(...)` and `request_from_message(...)` now
  require both values as additional arguments. [#3495]
- Use `std.re.Pattern` after database restore or deserialization: the first
  match recompiles its native code safely even when several actors share
  the pattern. Streaming MD5, SHA-256, and Wyhash hashers preserve their
  accumulated state and can continue hashing after restore. [#3509]
- Detect connections lost when an application resumes from its actor database.
  `net.TCPListenConnection`, `net.TLSListenConnection`, and `net.TLSConnection`
  now report `"resume"` through `on_error`, allowing owners to discard or
  recreate them. Accepted connections restored before callbacks were installed
  report it when `cb_install()` runs. Later writes and closes treat the old
  connection as closed instead of using stale socket or TLS handles. [#3502]
- Preserve custom exception rendering through parent-typed catches, actor
  replies, and serialization. `KeyError` retains the key's rendering
  implementation and formats it when displayed, preserving custom details
  without eagerly rendering the key. [#3449]

### Runtime
- Keep pending TCP connects, UDP sends, and TCP or child-process stdin
  writes alive until their completion callbacks run, including their owners,
  streams, and write buffers. This prevents garbage collection from freeing
  queued requests and corrupting output or crashing, especially on Windows.
  A failed UDP send now reaches its actor even when the actor closes the
  socket in the same turn. [#3603] [#3610]
- Preserve newly stored references when generational collection pauses a
  worker during an update. This also prevents intermittent write-barrier
  checker failures. [#3602]
- Reduce garbage-collection scanning by using object field types to identify
  pointer fields. Pointer-free objects need no scanning, and mixed objects
  scan only their pointer fields, so integer attributes no longer keep
  unrelated objects alive by resembling their addresses. Descriptors whose
  pointer fields fit in the first 62 machine words are computed at compile
  time, reducing startup work. Builtin `bigint`, `array`, `bitarray`, and
  `bitset` objects, plus objects allocated by `$NEW` and `$DNEW`, now use
  these field descriptions too. [#3566] [#3583] [#3595]
- Stop `dict`, `set`, and `flatdict` table hashes and unused slots from
  keeping unrelated objects alive by scanning only element references.
  Popped dictionary entries and vacated list slice slots release references
  to removed objects. In generational mode, a dirty large table is rescanned
  in full, which can increase collection pauses. [#3587]
- Prevent crashes and writes to freed memory while closing network sockets,
  timers, and other I/O handles by keeping them alive until libuv finishes
  closing them. Accepted TLS connections also detach their actor reference
  on end-of-stream or read errors before closing. [#3578]
- Exit reliably after a crash on Linux and macOS, including crashes while
  holding the garbage collector's allocator lock. Automatic backtraces
  stop the debugger after 30 seconds and end the crashed program within
  45 seconds; SIGTERM during crash handling ends it immediately. With
  `--rts-bt-dbg`, quitting the interactive debugger now ends the program
  with its original crash signal instead of exit status 0. [#3548]
- Log file, network, TLS, and database error messages literally, including
  `%` characters, instead of treating them as format strings. This prevents
  invalid memory reads and crashes when logging addresses or other text
  containing `%`. [#3534]
- Preserve shared-object references and container lengths during serialization
  on 64-bit Windows by using 64-bit values instead of its 32-bit C `long`.
  [#3537]
- Print complete unhandled exception messages, including text after embedded
  NUL bytes, both during startup construction and in running actors. [#3533]
- Read stdin when it is a regular file or a character device, as in
  `./prog < file` and `./prog < /dev/null`, which delivered nothing before.
  The reader follows what stdin is: a terminal, a pipe or Unix socket, a TCP
  socket, or a file. A failure to read stdin is logged. [#3508]
- Pass `None` to the handler of `env.stdio.stdin_install()` once stdin has
  ended: at the end of a file or a pipe, on Ctrl-D in a terminal, or when
  reading fails. A program that reads all of its input can finish there.
  Installing a handler after the end starts reading again, so in a terminal
  it gets the input typed after Ctrl-D. [#3508]
- Pass the text after bytes that are not valid UTF-8 on to the text handler
  of `env.stdio.stdin_install()`, and give each run of invalid bytes to
  `on_error` once. The invalid bytes used to stay in the decoder, where every
  later input failed on them again and no more text arrived. An input that
  ends inside a character no longer gives the handler an empty string. [#3508]
- Open `/dev/null` on stdin, stdout or stderr when a program starts with it
  closed, as in `./prog <&-`. A closed stdin used to read from a file of the
  runtime system, and with stdout and stderr closed every program aborted at
  exit. [#3511]
- Run environment and root initialization synchronously in one construction
  transaction, saving initialized actors and buffered messages before making
  startup and construction output runnable. Failed construction discards that
  output. [#3484]
- Allow unreachable objects to be collected by clearing stale pointers left
  by startup CPU discovery, worker stack-size queries, signal-handler setup,
  recycled collector mark stacks, and completed heap walks. Idle workers also
  clear caller-saved registers, including vector registers, before waiting
  for I/O, allowing handled messages and their actors to be collected.
  String and byte traversal also avoids retaining unrelated objects through
  stale stack entries during allocating operations such as formatting,
  splitting, and XML escaping.
  [#3478] [#3487] [#3491] [#3544] [#3587] [#3604]
- Keep generational collection progressing even with very small pause targets,
  preventing stalled collection and heap growth. Exiting threads wait for
  marking already in progress instead of being held up by a continuous stream
  of new collections. Blocks containing only freed objects return to the
  allocator for reuse, including those used for libuv allocations. [#3487]

### Documentation
- Explain immutable-dictionary operators, insertion order, shared storage,
  flattening, and the ownership rules for `freeze()`. [#3607]
- Explain immutable-list updates with `+` and slices, shared storage,
  flattening, and C access to elements spread across arrays. [#3601]
- Explain what immutable sets are for and what their operators cost.
  [#3611]
- Document standalone programs with `acton run`, extensionless shebang
  scripts, argument forwarding, and temporary build cleanup. [#3525]
- Document callback naming: use `on_` for callback parameters and
  past-tense names for handler functions, as in `on_connect=connected`.
  Update guide examples to follow this convention. [#3526]
- Update guide examples to put executable startup work in
  `action def __startup__()`, and clarify what runs during actor initialization
  and startup. [#3512] [#3568]
- Document named file generators and how their committed output can be
  embedded by derived modules. Show how generator commands can inherit
  standard streams for live output and interactive prompts. [#3510] [#3516]
- Document actor inheritance, abstract requirements, constructor scope,
  initialized abstract actors, and inherited initialization and startup
  behavior, attribute retention and declaration order, plus `@final`
  classes and actors. [#3497] [#3531] [#3567] [#3575]
- Explain numerical loop optimization in the compiler guide, including
  bounds-check hoisting, independent reductions, input transposition,
  convolution scheduling, and checked fallbacks. Describe the experimental
  Zig backend, vectorized reductions, cache tiling, panel transposition,
  and repeated passes over fixed-width rows. [#3576] [#3579] [#3581] [#3596]
- Document garbage-collector field descriptions, allocation kinds, and
  requirements for classes implemented in C, plus optional inline extension
  headers, shared string/byte storage, and buffer ownership.
  [#3566] [#3580] [#3589] [#3595]
- Explain C-pointer storage and restore behavior, generating only needed
  derived modules, and how incremental builds resolve imports after local
  module or dependency changes. [#3509] [#3498] [#3488]

### Testing & CI
- Run the Zig tests of base with `make test-base`, also part of `make test`.
  New tests build immutable lists, dictionaries, and sets at compile time,
  read them at run time, and check the `idict` and `iset` operators against
  a simple model. Benchmark immutable sets against sets in `test/perf`.
  [#3609] [#3611]
- Restore `utils/perf_compare` so it builds with the current actor rules
  and can compare benchmarks between two Acton builds. Build it and run its
  tests in `make test-benchgames` to catch future incompatibilities. [#3605]
- Install prebuilt Stack releases in macOS CI instead of building Stack and
  its dependencies through Homebrew. [#3594]
- Check the strict-aliasing regression in a `--fast` build, exercising the
  optimization that makes the test fail without `-fno-strict-aliasing`.
  [#3563]
- Restore builds of the `test/perf` benchmarks and build them as part of
  `make test-benchgames` so CI catches future compiler incompatibilities.
  Fix pipeline startup so the benchmark sends messages again, and update
  affected tests and Mandelbrot benchmarks to use `action` startup methods.
  [#3550] [#3571]
- Restore `make test-syntaxerrors-accept` and `make test-goldens-accept` by
  running syntax-error golden updates through the compiler test suite, which
  supplies the required `Paths_acton` module. [#3400]
- Add regression coverage for fields inherited from generic classes,
  including parent constructors, scalar and optional values, serialization,
  reflection, and subclasses imported from other modules. [#3538]
- Add a contiguous-array n-body benchmark alongside the object-based
  version, with regression tests for float-array indexing and `std.math.sqrt`.
  Add dense-matrix multiplication and counted-row n-body benchmarks to
  `make test-benchgames`. [#3523] [#3590] [#3596]
- Fix the Homebrew formula's installation test by moving executable work
  into `__startup__`, allowing package checks to compile its test program.
  Run the check with Homebrew's standard include-path environment now that
  the test no longer builds libc++. [#3517] [#3528]
- Retry failed cases once in the main GitHub Actions test suite after a
  complete first pass, rerunning only failed cases and required sequential
  predecessors. Write-barrier checker failures remain final on the first
  attempt. Scheduler tests allow for busy CI hosts, check that work-stealing
  replies arrive before the long job finishes, and limit each scheduler-test
  process to one minute. [#3490]
- Let slow `acton test stress` runs finish after the time budget ends, giving
  runs still in progress at least five seconds plus twice the slowest run
  seen so far. Runs exceeding that allowance still report `Test timeout`.
  [#3506]
- Prevent intermittent crashes in `acton test stress` with multiple workers
  by processing progress, timeout, and completion callbacks in the test runner
  actor, avoiding concurrent updates to its state. [#3485]
- Check Fleet Manager's generated specifications, run its tests, and build
  its release binaries with the newly built Acton package. Application checks
  follow their normal branches again after the `Show`/`Bool` migration.
  [#3483] [#3496]
- Save nightly Linux compile-cache snapshots immediately after the build,
  excluding temporary test artifacts so restored caches leave disk space for
  tests. Stabilize watch subprocess tests and refresh Linux CI caches after
  builtin interface changes. [#3494] [#3462] [#3484]
- Create release tags from the release branch's commit, allowing a release
  to exclude newer commits already merged into `main`. [#3504]

### Compatibility Notes
- C extensions: `B_idict.table` may hold shared storage with recorded
  changes rather than an ordinary dictionary table. Use `B_idict_getitem`,
  `B_idict_get`, and the `B_idict_keys`/`B_idict_values`/`B_idict_items`
  iterators instead of casting to `B_dict_base` or reading table entries
  directly. [#3607]
- `idict` comparisons treat identical value objects as equal without calling
  their equality implementation. This includes shared values such as a
  floating-point NaN that would compare unequal to themselves. [#3607]
- C extensions: `B_ilist` elements may span several arrays and its `data`
  field can be `NULL`. Replace direct array reads with `B_ilist_getitem`
  or `B_ilist_run`, keeping the immutable list reachable while using a run.
  [#3601]
- C extensions: `B_set` and `B_iset` no longer hold a `B_set_table` in a
  `data` field, and `B_set_base` is gone. Replace the `B_set_table_*` and
  `B_set_base_*` functions with `B_set_*` and `B_iset_*` ones, such as
  `B_set_contains`, `B_set_add`, `B_iset_contains`, and `B_iset_iter`.
  `B_iset.table` may hold shared storage with recorded changes, so read an
  `iset` through these functions rather than its table. [#3611]
- C extensions: `B_str` and `B_bytes` no longer guarantee a contiguous
  buffer. Their `str` field is now `bytes`, which can be `NULL`; replace raw
  reads and the removed `fromB_bytes` with `actStrRead`/`actBytesRead`, chunk
  cursors, or `actStrFlat`/`actBytesFlat`. Free the read helpers' temporary
  copy buffers on every exit path. The `actStrFromCString*` and
  `actBytesFromCString*` constructors without `Copy` now require permanent
  immutable storage; use `Copy` variants for other buffers, including
  garbage-collected memory. [#3589]
- C extensions: describe each instance field after `$class` in a class
  implemented in C with its `<C>G_GCFIELDS` macro, and allocate objects with
  `acton_new` using the class's `<C>G_GCKIND`. Pointer-free allocations are
  not cleared, so constructors must initialize every field. Keep GC pointers in
  pointer-typed fields such as `cptr`, never integer attributes. Classes
  implemented in C cannot be subclassed and may inherit only from classes
  without instance attributes; their methods and attributes can be used
  only within their own module. Initialize descriptors for hand-written
  method tables with `ACTON_GC_DESCRIBE`. Regenerate C sources and rebuild
  native extensions with the matching compiler and runtime. [#3566]
- Acton now rounds the product in `x * y + z` before adding `z`, even with
  `--fast`. Results can change on targets where the compiler previously
  fused these operations. Use `std.math.fma(x, y, z)` for a single rounding.
  [#3574]
- Replace explicit `proc` annotations on public actor methods and method
  signatures with `action`, including `__startup__` and generator entry
  methods. Unannotated methods retain effect inference, and private methods
  can still use `proc`. [#3568]
- Builtin native value and container classes, including `int`, `str`,
  `bytes`, and `list`, are now final: inheriting from them is rejected
  instead of risking memory corruption. `Env`, `EnvRTS`, `EnvRandom`,
  `EnvVar`, `Stdio`, `Process`, and native file and network actors are also
  final. This prevents forging runtime and random capabilities by
  subclassing their environment types. Use composition or functions to
  extend final types; Acton-defined exceptions remain open to inheritance.
  [#3567] [#3570]
- Recreate persistent actor databases when upgrading. New builtin
  serialization classes shift the IDs assigned to application classes, so
  serialized application objects from older builds cannot be reused either.
  [#3449] [#3509] [#3518] [#3601] [#3607] [#3611]
- Default arguments exposed by public functions, methods, constructors, or
  callable type aliases may no longer refer to private names. Make names
  used in exported defaults public, or keep the callable private. [#3524]
- Move custom `__str__` and `__repr__` methods into `extension MyType(Show)`
  and `__bool__` into `extension MyType(Bool)`. A `Show` extension must supply
  both methods. Classes using inherited defaults need no new declarations.
  Place extensions before callers that should use them; later extensions do
  not change implementations already selected in earlier declaration groups.
  [#3449]
- Rendering and truth tests now select implementations from static types and
  available protocol arguments. Values widened to `value` use its default
  representation, and every value except `None` is true under its default
  truth policy, including numeric zero and empty containers. Carry `Show` and
  `Bool` bounds through generic APIs, such as `def truth[A(Bool)](x: A)`, to
  preserve callers' implementations. Missing bounds can silently select
  defaults even when the code compiles. [#3449]
- Indexing and Mapping protocols now require `Show` for keys. Review generic
  indexing helpers, custom exception renderers, and assertion wrappers for
  the bounds needed to preserve custom rendering. Explicitly annotated
  variadic print wrappers need a row bound, for example
  `emit: [P(Show)] => (*P) -> None`. [#3449]
- Structured logging keeps its `dict[str, ?value]` payload API and builtin
  scalar and container formatting. Unknown user classes use the default
  representation because the payload no longer carries their individual
  `Show` implementations. [#3449]
- C extensions: ordinary class method tables no longer contain `__str__`,
  `__repr__`, or `__bool__` slots. Use `Show`/`Bool` protocol arguments or
  appropriate native helpers instead. Regenerate dependent modules and
  rebuild native extensions with the matching compiler and runtime. [#3449]
- C extensions: replace `$GCINFO` with `$name` when accessing a class's
  name in its method table. The field's type and position are unchanged.
  [#3552]
- C extensions: include `builtin/int.h` instead of the removed headers for
  individual fixed-width integer types, such as `builtin/u64.h`. [#3558]
- C extensions: replace the removed `actStrFromLiteral` helper with
  `actStrFromCStringLength` for shared UTF-8 data with a known byte length.
  Regenerate C sources with the matching compiler. [#3561]
- C extensions: string data is no longer NUL-terminated, and `fromB_str`
  has been removed. Read `B_str.str` with its `nbytes` length, or use
  `actStrToCString(s, nul_error)` for a NUL-terminated copy that rejects
  embedded NUL bytes. `actStrFromCStringLength` now accepts shared input
  without a trailing terminator; keep it immutable and alive while the
  Acton string uses it. [#3539]
- C extensions: list and ilist lengths, capacities, and iterator positions
  now use `int64_t`. Dictionary element counts use `int64_t`, and stored
  hashes use `uint64_t`. Update code that accesses these layouts and rebuild
  native extensions against the matching headers. [#3536] [#3537]
- C extensions: access compiler-owned optional scalar fields through the
  generated `G_optional_get_`, `G_optional_box_`, and `G_optional_set_` helpers
  for each class and field instead of assuming a boxed pointer slot. [#3470]
- C extensions: replace the removed `$Actor` runtime type, `$ActorG_methods`
  table, and `$ActorD_` method names with `B_Actor`, `B_ActorG_methods`, and
  `B_ActorD_` respectively. [#3484]
- C extensions: invoke `proc`, `mut`, and `pure` closures through `__call__`
  instead of the removed `__exec__` slot. Action closures now expose only
  `__asyn__`, which returns a `B_Msg` without taking a continuation. Update
  hand-written closure method tables to match. [#3475]
- Keep pointers that may be restored from a database or deserialized in
  `?cptr` fields: restore clears pointers to `NULL`, so an optional pointer
  becomes `None`, while a non-optional `cptr` can become `NULL` against its
  type. Reopen or report lost resources on resume or next use. C code storing
  GC pointers in these fields must use the write barrier, for example
  `ACTON_STORE`; a `cptr` does not free C-owned memory. [#3509]
- An actor declared without constructor parentheses, such as `actor Name:`,
  is now abstract and cannot be instantiated. Write `actor Name():` for a
  concrete actor with no parameters. The builtin `Actor` is also abstract;
  replace `Actor()` with an instance of a concrete actor. A child's
  `__startup__` override replaces its parent's startup; call
  `Parent.__startup__()` from the override if the parent's work is needed.
  [#3497]
- Stdin handlers take `?str` or `?bytes` and get `None` at the end of stdin.
  A handler of `env.stdio.stdin_install()` that takes `str` or `bytes` no
  longer type-checks. Earlier versions accept a handler that takes `?str` or
  `?bytes` too, so code can change its handlers first. [#3508]
- `std.http.Server` and `TLSServer` name their connection handlers
  `conn_received` and `conn_failed`, which were `on_conn_receive` and
  `on_conn_error`. Code that gives them to its own connection with
  `cb_install` needs the new names. `Listener` and `TLSListener` name their
  handlers `listened` and `accepted`, which were `on_conn_listen` and
  `on_listener_accept`. [#3526]

## [0.32.0] - 2026-11-26

This release makes Acton programs and builds faster. Actor scheduling uses a
ready queue for each worker, and idle workers steal queued actors from other
workers. On an M4 Pro with eight workers, the `pairs` and `ring_tokens` tests
in `test/perf` ran about 20 to 25 times faster, and `pipeline`, `hot_server`
and the fleet `load` test took 43% to 65% less time. The garbage collector
uses less CPU time and memory by default, and opt-in generational collection
shortens pauses on large heaps. Generated code allocates less, and Acton
compilation of large generated modules is about three times faster, excluding
the native build. Actors now run `__startup__` automatically after
construction, and the library modules that were in both base and std are only
in std; see the Compatibility Notes for these and other changes that need
updates to existing code.

### Language
- Add `embed("path")`, an expression of type `bytes` whose value is the
  content of a file, as in `banner = embed("data/banner.png")`. The content is
  part of the executable, so the program needs no file when it runs. The path
  counts from the project root, or from the directory of a file that is
  compiled without a project. A build compiles the module again when the file
  has new content, and stops when the file changes while the build runs.
  `acton build --watch` and `acton test --watch` build again when an embedded
  file is saved or created.
  `embed` is now a reserved word: a variable, a function, a parameter or a
  class with this name needs another name, and an attribute is written
  `x."embed"`. The guide page "Embedding files" has the rules for a path and
  the limits. [#3463]
- Use pure functions and lambdas as `action` callbacks. The compiler adapts
  them to return completed messages, computing their result immediately
  without scheduling an actor. The effect hierarchy now includes
  `pure <= action`; `action` is no longer a subtype of `proc`. [#3471]
- Call `action` callbacks consistently inside and outside actors. Assignments,
  returns, and other calls that use a result wait for the reply; calls used
  as statements send without waiting, including forced unwrapping (`!`),
  optional chaining, and conditional expressions. This prevents deadlocks
  when a callback sends to an actor waiting for its caller. [#3300] [#3471]
- Construct actors directly in the parent actor, completing declarative
  initialization before the new actor processes messages. A defined
  `__startup__` method is scheduled automatically before messages sent during
  construction. If construction fails, discard its newly created actors and
  staged messages; startup failures are handled by each actor separately.
  Constructors use the new `com` effect for actor construction and asynchronous
  message sending, without waiting for replies or allowing mutation. Constructor
  checks reject uses of actor `self` that could observe uninitialized state,
  including through other constructors. [#3442]
- Use `raise` in expressions, such as
  `port if port >= 0 else raise ValueError("invalid port")`, including actor
  initializers. A raise expression fits any expected result type and adds no
  effect beyond evaluating its exception. Effect names such as `pure`, `com`,
  and `proc` can also be used as ordinary names outside effect annotations.
  [#3442]
- Select the most specific admissible protocol implementation when both a
  parent class and its child implement the protocol, regardless of extension
  declaration order. Generic calls retain their supplied implementation;
  calls through an explicitly parent-typed value still use the parent's
  implementation. [#3439]
- Reject files that mix tabs and spaces in block indentation, even on separate
  lines or in separate functions. Use one style throughout each file;
  whitespace inside strings, comments, and continuation alignment does not
  affect this check. Diagnostics point to the first conflicting character.
  [#3372]
- Give parameters explicit defaults, for example
  `def collect(items: list[int]=[])`; a nullable type alone no longer makes an
  argument optional. At a call such as `collect()`, the compiler supplies the
  declared expression as the missing argument. Defaults may be literals,
  constructor calls, or module-level values resolved in the function's own
  module; explicitly passing `None` keeps it as `None`. Because defaults become
  ordinary call arguments, `int` and `bool` values can stay unboxed, reducing
  allocation and conversion overhead. Defaults used across modules also keep
  their own protocol implementations when caller and callee share a name.
  [#3211] [#3349]
- Reject `str` literals whose escaped bytes are not valid UTF-8 at parse
  time. `"\xc3\xa9"` and adjacent `"\xc3" "\xa9"` both encode `é`,
  while `"\xff"` is a syntax error; use `bytes` literals for arbitrary bytes.
  The compiler also precomputes literal byte and character counts, avoiding
  UTF-8 decoding during program startup. [#3301]

### Compiler & Build
- Generate Acton modules from schemas or data during `acton build` and
  `acton test`, without checking generated sources into the project. Declare
  `derived_modules` in `Build.act`, for example
  `schema: (function=gen.schema, inputs=["data/schema.txt"],
  args=(prefix="S"))`. A function in the project or a dependency receives
  input-file paths, sizes, SHA-256 hashes, and a `read()` method through
  `std.build.derive.InputFile`. It returns one module as a `str` or several
  as a `dict[str, str]`; other modules import them normally. Regenerate when
  inputs, the entry, code used by the function, or the compiler change.
  Wildcard names such as `layers.*` allow any number of modules below that
  name, without editing `Build.act` when input files are added or removed.
  Modules no longer returned are removed together with their compiled output.
  `acton build --watch` and `acton test --watch` react to input-file saves,
  additions, and removals, including in local dependencies; builds stop if an
  input changes while they run. The guide page "Derived modules" describes
  generator functions and input paths. [#3467] [#3468]
- Avoid needless native recompilation after edits to a module's function
  bodies, comments, or native extensions. Generated headers declare only the
  module's source names and are rewritten only when their text changes,
  letting Zig reuse objects for modules that merely include them. [#3459]
- Rebuild native extensions when their hand-written C (`.ext.c`) or project
  files they include change or disappear, and rerun tests that depend on
  them. Incremental builds no longer silently reuse old native code after an
  extension-only edit. Project includes are tracked through nested includes;
  macro-based includes conservatively track other files under `src/`.
  Files included only through headers outside the project, and macro-based
  includes in single-file builds, remain outside this tracking. [#3392]
- Regenerate cached C when imports, source locations, `--dbg-no-lines`, or
  the compiler build changes, including after signature-only or interrupted
  builds and when rebuilding `__builtin__`. This prevents stale import
  initialization and incorrect source locations in diagnostics. Comment-only
  edits refresh generated source locations without changing headers or
  rebuilding modules that include them. Cached interfaces and output record
  the compiler build, so switching back to an older compiler refreshes them
  too. The CLI and language server from one installation share this identity;
  `--ignore-compiler-version` allows reuse across builds. Existing projects
  regenerate their C once after upgrading. [#3392] [#3457]
- Refresh missing or stale module documentation pages even when the module
  itself needs no type checking, including after language-server checks,
  `acton build --skip-build`, or `acton test list` updated its cached
  interface without writing documentation. [#3457]
- Recover from truncated cached module interfaces (`.tydb`) by rebuilding
  them instead of crashing with SIGBUS. Install `--tydb` copies only after
  copying succeeds, preserving the previous copy if copying fails. [#3456]
- Prevent intermittent compiler crashes on arm64 during concurrent parsing,
  including the first parse of `Build.act`. Initialize shared parsers before
  starting concurrent parses, including language-server type parsing. [#3455]
- Reuse compiled runtime and bundled native libraries between projects,
  avoiding a separate rebuild for every project directory. Resolved dependency
  paths let Zig reuse the same cached objects across projects. [#3411]
- Reuse unchanged base-library modules on repeated builds instead of
  needlessly parsing and type checking them again because of their imports
  of `__builtin__` and other base modules. [#3458]
- Speed up compilation of large generated modules through compact name
  storage, cheaper name comparisons, and concurrent content hashing. On an
  M4 Pro, compact name storage reduced Acton compilation of half the generated
  `juniper_crpd` module from 54.3 to 18.0 seconds, about three times faster,
  excluding the native build. Content hashing in that workload fell from 25.8
  to 4.6 seconds, and cached-interface writing from 11.3 to 2.0 seconds.
  Further hashing improvements cut full-module hashing from 9.8 to 6.1 seconds.
  Content hashes and generated C are unchanged. Existing cached module
  interfaces (`.tydb`) are rebuilt for the new name encoding. [#3282] [#3284]
  [#3286]
- Reduce allocation in generic code by sharing protocol witnesses, the objects
  that supply operations such as equality and hashing for a type. Build reusable
  witnesses once per module and share repeated constructions within a function
  call when they depend on its protocol arguments, including those introduced
  by default arguments. Use `--witness-stats` to report the constructions left
  after sharing as one JSON line per compiled module. [#3354]
- Reduce protocol-dispatch overhead for builtin operations, including `len()`,
  list operations, dictionary lookups and updates, set operations, string and
  byte comparisons, and `bigint` and `complex` arithmetic. Calls on known
  builtin types use shared native implementations directly, omitting unused
  protocol arguments while preserving generic and user-defined dispatch. This
  also covers dictionaries and sets with generic key or element types,
  including immutable variants. [#3383] [#3391]
- Generate less C and smaller binaries for programs with many closures by
  sharing equivalent closure classes, call adapters, and serialization code.
  Avoid redundant boxing in identity lambdas and unnecessary forwarding
  continuations while retaining bounded C stack use. Generated closure support
  lives beside each module's C file as `<module>.closures.inc`, making the C
  easier to inspect and avoiding repeated rebuilds for packages named
  `Generated` on case-insensitive filesystems. Common continuation, `proc`,
  and `action` closures with reference captures now reuse runtime layouts and
  support routines, further reducing generated C and native build time.
  [#3262] [#3303] [#3380]
- Avoid allocating temporary attribute-name strings in generated
  `__get_attr__()` methods, reducing allocation and garbage-collection work
  during reflective property lookup. [#3374]
- Reduce temporary allocation for builtin slicing such as
  `items[start:stop:step]`. Keep fresh slice objects and their integer bounds
  on the C stack for lists, immutable lists, strings, bytes, and bytearrays,
  including slice assignment and deletion on lists and bytearrays. Stored
  slices and generic or user-defined slicing keep their usual allocation
  behavior. [#3402]
- Reduce allocation in synchronous `for` loops over builtin collections by
  keeping compiler-created iterators on the C stack. This covers mutable and
  immutable lists, dictionaries and sets, dictionary keys/values/items,
  strings, bytes, bytearrays, arrays, bitarrays, and bitsets. Explicit iterator
  variables, user-defined iteration, and iterators kept across suspension
  retain their ordinary allocation behavior. [#3302]
- Inspect parameter lifetimes with `--escape-analysis`. The compiler now
  checks `Hashable.hash` lifetimes across modules, and incremental builds
  recheck dependent code when a helper's lifetime behavior changes. Existing
  cached module interfaces are rebuilt for the new analysis data. [#3290]
- Correct reads of captured variables in nested functions and callbacks when
  an enclosing `try` block reassigns them. `None` checks, type inspection, and
  JSON encoding now see the captured value, while shadowing parameters and
  local variables keep their own bindings. [#3363]
- Compile selected, renamed, and wildcard imports of module-level numeric
  and boolean values correctly, avoiding crashes and C compilation errors.
  [#3367]
- Preserve numeric result types in compound expressions involving fixed-width
  integer shifts, such as `(value >> n) & mask`. Mixing an `int` shift count
  with a signed or unsigned fixed-width operand no longer introduces invalid
  pointer casts in generated C. [#3382]
- Build dynamic module libraries with their package dependencies' headers,
  allowing REPL inputs such as `import std.math` to compile. On macOS,
  include modules imported only by a dynamic library in its host executable
  and retain their symbols in optimized builds, preventing load-time
  missing-symbol errors and crashes when first importing a module in the
  REPL. [#3298] [#3407] [#3412]
- Keep cached output for modules with dots in their filenames, including
  names such as `y.root`, and binaries for nested modules such as `sub.x`,
  avoiding needless recompilation or reinstallation on every full build.
  Watch mode and the language server remove cached interfaces, generated C,
  and generated startup code for deleted modules from the correct project
  directory. Full builds also remove generated startup code and binaries when
  a module loses its root actor. [#3285] [#3289] [#3292]
- Recheck source changes made while a build is reading a module, preventing
  later builds from silently reusing an older version. Take file metadata
  before reading, and parse and hash the same bytes from a single read.
  [#3440]
- Reject invalid root actors with a compilation error and nonzero exit status,
  instead of reporting success without producing an executable. The diagnostic
  points to the actor and explains why it cannot be a root, including an
  environment parameter inferred as a type other than `Env`. `--root` must name
  an actor defined in the module. [#3355]
- Compile mutually dependent protocol extensions correctly when their
  implementations are used inside methods, including equality methods
  inherited through another protocol. [#3356]
- Compile fields, methods, parameters, and local variables named `stdin`,
  `stdout`, `stderr`, or `ERROR` without collisions with C header macros,
  including musl and Windows headers. Names with `A_` prefixes remain distinct
  from the compiler's escaped spellings. [#3364]
- Report imports of deleted modules in watch builds and language-server
  diagnostics, as ordinary builds do, instead of reusing stale cached module
  information. Watch builds stop at the missing import rather than failing
  later with an internal compiler error during native compilation. [#3469]
- Recheck dependents when a module loses its last public name, reporting the
  missing export as a type error instead of failing during code generation.
  Reuse only a module's own cached interface, even when another module on the
  search path has the same name. [#3325]
- Report duplicate actor and function names in top-level declaration groups
  at the second definition, instead of crashing the type checker, reporting
  unrelated type errors, or generating invalid C. Duplicate-name checks also
  scale better for large groups of declarations. Also reject duplicate methods
  in classes, protocols, and extensions at the second definition, and report
  a signature placed after its method as an illegal override. [#3274] [#3277]
- Upgrade the bundled Zig toolchain to Acton's fork at
  `0.18.0-dev.1240+acton.3`, fixing shared-cache deadlocks during concurrent C
  compilation, incremental compilation, native code generation, and linking
  on glibc 2.27. Source builds download the matching compiler and standard
  library for Linux and macOS and verify the archive's pinned checksum.
  Update native library builds for the new toolchain. Add native optimization
  flags:
  `--debug`, `--safe`, `--fast`, and `--small`. The existing `--release`,
  `--release=fast`, `--release=safe`, and `--release=small` forms remain as
  compatibility aliases. [#3249] [#3254] [#3378]
- Key Zig's configuration cache by the absolute project root, preventing
  concurrent single-file and scratch builds from sharing incompatible cached
  configurations and failing with missing configuration files. [#3258]
- Correct cleanup for `return`, `break`, and `continue` that leave a plain
  nested `try` inside a continuation-converted `try`, preventing crashes when
  an enclosing `finally` clause runs. [#3241]

### CLI & Project Workflow
- Build projects that share dependencies safely from concurrent CLI commands
  and language-server checks. Wait for each dependency's compiler lock before
  reading or rewriting its outputs, preventing incompatible cached interfaces
  and mixed generated code from competing compiler builds. [#3457]
- Rebuild in watch mode after saving a native extension (`.ext.c`) or other
  files under `src/`, including headers. Watch source directories and
  `Build.act` files of local dependencies as well. Editor temporary files
  and cached-interface copies written by `--tydb` are ignored, so watch
  builds with `--tydb` settle normally. Changes to included files outside
  `src/` require a manual build or a save of the extension. [#3392]
- Rerun cached tests when runtime or GC environment settings, native build
  flags, or Zig dependencies change, including local dependency files.
  `acton test --no-cache` now stores fresh results, so subsequent runs use
  them instead of older cached results. [#3392]
- Keep `acton test scale` from failing with "memory monitoring unavailable"
  when a sample exits while another thread collects its result. [#3452]
- Remove `--always-build` from compilation commands and `acton sig`. To force
  source checking, delete cached module interfaces under `out/types` (or the
  configured output directory's `types` subdirectory) and rebuild. [#3376]
- Keep watch builds running after overlapping file changes, and retry failed
  or interrupted dependency fetches on the next change without restarting
  watch mode or editing `Build.act`. The language server also retries these
  fetches on subsequent edits. [#3325]
- Set the runtime worker limit with
  `build_options = {"max_wthreads": "1023"}` in `Build.act`, allowing
  applications on large machines to use more than 255 workers. Values from
  4 to 65535 apply consistently to the application, its dependencies, and the
  standard library; the default remains 255. Runtime tables reserve about
  1 KiB per allowed worker even when fewer workers run. At runtime,
  `--rts-wthreads` requires a whole number of at least 1; invalid values fail
  with an error instead of hanging or crashing. [#3297] [#3350]
- Fail with a clear error and nonzero exit status when a single-file or
  watch-mode build names a source file that does not exist, instead of silently
  compiling nothing or other project modules. This also applies when multiple
  input files are named. [#3260]
- Build single files named `acton_scratch.act`, or beginning with
  `acton_scratch.`, without mistaking the filename for a project prefix. [#3325]

### Editor & LSP
- Reuse the cached project plan when edits only move imports, such as changes
  to comments or docstrings above them, avoiding project discovery on each
  edit. Cached checks now include whole declared build libraries and their
  imports, and consistently remove generated output for deleted source files.
  Superseded checks stop during cached-interface reads instead of delaying the
  next check; Ctrl-C also interrupts these reads in command-line workflows.
  [#3325]
- Resolve imports and report syntax and type errors in derived modules
  through the language server, using source from the last build. Run
  `acton build` to refresh generated modules; editor checks do not run
  generator functions. [#3467] [#3468]
- Find what keeps a GC object alive in a stopped program with LLDB's
  `acton refs ADDRESS`, which follows incoming pointers back to roots.
  Inspect worker exception-frame references with `acton jump0` and actors'
  mailboxes and pending outgoing messages with `acton outgoing ACTOR`.
  [#3451]

### Standard Library
- Breaking: the library modules that were in both base and std are now only
  in std. Import them with the `std.` prefix, for example `import std.json`
  and `std.json.encode(...)`: aon, argparse, base64, buildy, compress.gzip,
  compress.zlib, crypto.hash.md5, diff, hash.wyhash, http, json, math, qcheck,
  random, re, term, uri and xml. Base keeps `__builtin__`, `testing`,
  `logging`, `time`, `file`, `fs`, `net` and `matrix`. The guide and examples
  use the new imports. [#3408] [#3410]
- Breaking: `testing` keeps the test types and asserts, and the test runner
  moved to `std.testing.runner`. Test discovery imports the runner automatically
  for modules that import `testing`; custom runners must use the new namespace.
  `NotEqualError` takes `print_diff` instead of `diff_str`, and the runner
  renders the diff when it reports the failure, so `str()` of a `NotEqualError`
  no longer contains the diff. [#3409]
- Breaking: remove the `snappy` module. Use the
  [acton-snappy](https://github.com/actonlang/acton-snappy) package instead.
  [#3415]
- Reduce HTTP response sizes by enabling `compress=True` on `std.http.Listener`
  or `std.http.TLSListener`. Text responses of at least 1 KiB use gzip or deflate
  according to `Accept-Encoding` when compression makes them smaller. Partial
  and already encoded responses stay unchanged. Cache headers vary on
  `Accept-Encoding`, and existing strong ETags become weak after compression.
  `std.http.Client` requests and decodes gzip/deflate responses by default,
  removing `Content-Encoding` and `Content-Length` after decoding. Set
  `compress=False` to disable this client behavior. [#3404]
- Send binary response bodies through `std.http.Server` and `std.http.TLSServer`,
  enabling transfer of binary content like images and response compression.
  [#3403]
- Compress and decompress byte buffers in gzip and zlib formats with
  `std.compress.gzip` and `std.compress.zlib`. Each module provides `compress()`
  and `decompress()`; invalid compressed data raises `ValueError`. [#3404]
- Inspect and control the runtime through `env.rts`, an `EnvRTS` object
  that can be passed to components needing runtime access. Query collector
  settings with `gc_info()`, heap and collection totals with `gc_stats()`,
  process memory and CPU time with `process_stats()`, and worker names,
  actual stack sizes, and scheduling counters with `worker_info()` and
  `worker_stats()`. Stack sizes are `None` until available. Inspect I/O
  handles across workers with `io_handles()` and control collection with
  `gc()`, `enable_gc()`, and `disable_gc()`.
  [#3399]
- Add `std.syslog`, a new module for sending and receiving syslog messages
  over UDP, TCP, and TLS. Use `Client` and `Server` for UDP, or `StreamClient`
  and `StreamServer` for TCP and TLS. The module includes an RFC 5424 codec
  with structured data and a decoder for canonical RFC 3164 messages. Clients
  limit startup queues; UDP servers report malformed or oversized datagrams and
  keep listening. Streams use octet counting (RFC 6587 for TCP, RFC 5425 for
  TLS) to preserve newlines and binary message bodies. Stream servers limit
  message sizes and connection counts; framing errors close only the affected
  connection, while malformed complete messages are reported and skipped. Use
  `frame()` and `StreamDecoder` for custom stream transports. Enable TLS with
  `tls=True` on `StreamClient`, or supply `cert_pem` and `key_pem` to
  `StreamServer`. Clients verify server certificates and hostnames by default;
  private CAs, client certificates, and custom peer verification are supported.
  Forward `logging` records through any client with `Sink(client.send)`,
  mapping levels to syslog severities and retaining timestamps and formatted
  text. Log data is appended to the message body. `APP-NAME` defaults to the
  outermost named handler; set `app_name` to override it.
  The guide includes runnable UDP and TCP examples and TLS configuration.
  [#3323] [#3344] [#3375] [#3384]
- Use `logging.Logger` from `com` code without waiting for the handler's
  output level. Each message is sent asynchronously and filtered by the
  handler, removing synchronous level queries and their short-lived cache.
  [#3471]
- Add `env.random`, the capability to draw secure random numbers, and the
  builtin `Random` protocol it implements. `rand_u64()` and `rand_bytes(n)`
  come from a per-thread ChaCha8 generator seeded from the operating system,
  and run in the calling actor without a message to `Env`. The protocol adds
  `rand_int()`, `rand_float()`, `below(n)` and `between(lo, hi)`, with
  half-open ranges and no modulo bias. Take `EnvRandom` where the numbers must
  be secure, and any `Random` where they need not be. [#3424]
- Add the seeded `Xoshiro256` generator to `std.random`, and the functions
  `shuffle(r, items)` and `shuffled(r, items)`, which take any `Random` and
  any sequence with a length and `int` indexes, such as `list`, `str` or
  `bytes`. `shuffle` reorders a mutable sequence in place; `shuffled` returns
  a reordered copy of the same type. A seed gives the same sequence on every
  platform and from one release to the next. [#3424]
- Read the bound address and port with `endpoint()` on `net` UDP, TCP, and
  TLS listeners, HTTP(S) listeners, and `std.syslog` servers. HTTP(S) listeners
  also accept `on_listen(listener, error)`, reporting readiness with
  `error=None`. Listen on port 0 and query `endpoint().port` from that callback
  to discover the assigned free port. [#3418]
- Add `std.crypto.aead.aes_gcm` for authenticated encryption with AES-GCM,
  backed by Zig's `std.crypto`.
  `encrypt(env.random, key, plaintext, associated_data)` draws a random nonce
  for each message and returns nonce, ciphertext and tag together, so callers
  handle no nonces. `decrypt` raises `DecryptionError` for a modified
  ciphertext, the wrong key or mismatched associated data.
  `generate_key(env.random)` returns a 32-byte AES-256 key; 16-byte AES-128
  keys are accepted too. [#3426]
- Add `std.crypto.hash.sha256` for SHA-256 digests, backed by Zig's
  `std.crypto`. `hash(data)` returns the 32-byte digest of a `bytes` value.
  A `Hasher` takes data in pieces with `update`; `finalize` returns the
  digest of the data given so far and does not change the hasher. [#3454]
- Embed a directory of assets with `std.build.derive.embed_files` in
  `derived_modules`, for example
  `assets: (function=std.build.derive.embed_files, inputs=["web/"],
  args=(strip="web"))`. Import `assets` and read `assets.files["/index.html"]`
  to get `web/index.html` as `bytes`. The generated `dict[str, bytes]`
  uses `embed` for each file, so content-only edits recompile it without
  rewriting source. Invalid embedding paths stop the build.
  Write custom generators with `embed_call()` and `str_literal()`, and test
  them without filesystem fixtures using `input_of(path, content)`. [#3467]
- Use private CAs and client certificates with `net.TLSConnection` and
  `net.TLSListener` through `ca_pem`, `cert_pem`, and `key_pem`.
  Listeners request client certificates with `client_auth=True`. Set
  `server_name` to choose the name checked and sent as SNI independently of
  the connection address.
  Both ends support `verify_peer` for certificate pinning or custom trust
  decisions: with the default `verify_tls=True`, it can only reject a verified
  certificate; with `verify_tls=False`, it decides whether to accept the peer.
  Connections expose the peer certificate chain, verification flags,
  negotiated ALPN protocol, and TLS version through `tls_info()`, plus socket
  addresses and ports through `endpoints()`. Listeners support ALPN and report
  their bound address and port, including a port selected by listening on 0.
  [#3346]
- Bound TLS connection attempts, including the handshake and custom peer
  verification, with `connect_timeout`, defaulting to 10 seconds. This default
  also applies to HTTPS clients. Listeners limit handshakes to 60 seconds by
  default with `handshake_timeout`; set it to 0 for no limit. Closing a client
  cancels an attempt in progress, and closing a listener aborts unfinished
  handshakes while keeping accepted connections open. Failed handshakes report
  certificate rejection reasons or peer alerts when available. [#3346]
- Compile regular expressions once with `std.re.compile(pattern)` and reuse the
  resulting `Pattern` across calls and actors. Count or replace non-overlapping
  matches with `std.re.count(pattern, string)` and
  `std.re.replace(pattern, string, replacement)`, or the corresponding `Pattern`
  methods, without building a `Match` object for each result. Replacement text
  is literal: backslashes and group references are ordinary text.
  `std.re.matches` and `std.re.split` also compile once per call instead of once
  per match. Compiled patterns use PCRE2 JIT on ARM64 and x86_64, with
  interpreter fallback for unsupported patterns, unavailable executable memory,
  JIT stack exhaustion, and explicit resource limits. Scans avoid repeated
  UTF-8 validation and duplicate zero-width matches. Temporary matching data
  uses C allocation to reduce GC work and is freed even when matching or
  result construction raises.
  On an Apple M1 with a 25 MB input, a regex-redux program using bulk operations
  took 33% less elapsed time and 80% less peak memory than the previous
  implementation. JIT reduced median elapsed time for the bulk version from
  5.09 to 1.17 seconds. [#3271] [#3278] [#3336] [#3341]
- Split `str`, `bytes`, and `bytearray` on runs of whitespace by calling
  `split()` without a separator or with `None`. Leading and trailing whitespace
  produces no empty pieces; `maxsplit` keeps the unsplit remainder. Strings
  recognize Unicode whitespace, while byte containers use ASCII whitespace.
  [#3337]
- Parse large and chunked HTTP bodies incrementally, avoiding repeated scans
  and copies as data arrives. HTTP and HTTPS servers answer pipelined requests
  in request order and honor connection-close decisions per request; clients
  avoid sending queued requests twice. Correctly frame responses to `HEAD` and
  status codes 1xx, 204, and 304. User callbacks run asynchronously, allowing
  them to call back into the HTTP actors without deadlocking. [#3335]
- Stop a `net.TCPListener` with `close()` while keeping accepted connections
  open. Query `endpoint()` to discover the bound address and port, including
  the port chosen when listening on port 0. TCP clients and accepted
  connections expose both addresses and ports through
  `endpoints()`. Failed listeners also release their socket handles, and
  accepting connections no longer leaks a handle per connection. Accepted
  connections keep their socket I/O on the listener's worker thread; callbacks
  still run in the actors that installed them. Accepted connections dropped
  before `cb_install()` close when garbage collected. Listening sockets and
  connections with callbacks installed keep their actors alive; close them
  explicitly when done. [#3329] [#3331] [#3332] [#3333]
- Report TCP read and write errors, including peer resets, through `on_error`
  and close the failed connection. `TCPConnection` and `TCPListenConnection`
  also provide `abort()` to discard unsent data and close with a TCP reset.
  Ordinary `close()` sends queued data before closing. [#3330]
- Complete each TCP connection attempt with one `on_connect` or `on_error`
  callback, unless `close()` or `abort()` cancels it. Connection timeouts now
  cover DNS resolution, and callbacks and timers from abandoned attempts no
  longer affect later reconnects. Close failed sockets and the losing IPv4 or
  IPv6 socket when the other address family connects. [#3331]
- Reach link-local IPv6 peers using zone identifiers in TCP and UDP addresses,
  for example `fe80::1%eth0` or `fe80::1%2`. Returned scoped addresses retain
  their zone so they can be used for replies. Interface names are supported on
  Unix; Windows requires numeric interface indices. Unknown interface names
  are rejected. [#3342]
- Send UDP datagrams from a dual-stack `net.UDPListener` bound to `::` to
  IPv4 addresses on macOS, matching Linux behavior. [#3431]
- Make `net.lookup_aaaa()` report an error on macOS for IPv4 addresses and
  names with only IPv4 addresses, instead of returning IPv4-mapped IPv6
  addresses. [#3432]
- Absorb UDP datagram bursts with `net.UDPListener`'s `recv_buffer_size`
  parameter and `set_recv_buffer_size()` and `get_recv_buffer_size()` methods.
  The default of 0 keeps the system receive-buffer size; the operating system
  may cap requested sizes, and Linux reports twice the size set. [#3326]
- Include the destination address and port in UDP send errors from
  `net.UDPConnection` and `net.UDPListener`, including invalid addresses.
  [#3328]
- Send UDP datagrams to host names with `net.UDPListener.send()`, resolving
  them to the listener socket's address family. Failed lookups report the
  destination through `on_error`. Each send resolves the name again, so DNS
  resolution can delay it past later sends to numeric addresses. [#3343]
- Access environment variables, standard I/O, and child processes through
  `env.vars`, `env.stdio`, and `env.process`. Pass individual service actors to
  components that need only one service. Start children with
  `env.process.spawn()` for streaming output or `env.process.run()` to collect
  output on exit; both support working directories, custom environments, and
  timeouts. Environment services initialize before the root actor starts.
  The old `process` module and `Env` forwarding methods are removed; call
  the service actors directly. [#2768] [#3315] [#3317]
- Send SIGTERM to running child processes when their Acton program exits.
  Set `terminate_on_exit=True` in `env.process.spawn()` or
  `env.process.run()`; by default, children keep running. [#3450]
- Handle individual key presses on Unix terminals with
  `env.stdio.set_stdin(raw=True)`, receiving control keys such as Ctrl-C as
  input bytes. Set `raw=False` to restore the previous settings; terminal
  settings are also restored on normal exit, SIGHUP, SIGQUIT, and handled
  crashes.
  Check each stream with `stdin_is_tty()`, `stdout_is_tty()`, and
  `stderr_is_tty()`. Installing a new stdin handler replaces the previous
  handler without starting a competing reader. [#3419]
- Read the size of the terminal on stdout, in columns and rows, with
  `env.stdio.term_size()`. It is `None` when stdout is not a terminal or the
  terminal reports no size. On Windows it is the size of the visible window
  of the console. [#3436]
- Add `std.term.display_width()`, the number of columns a string takes on a
  terminal. CJK ideographs and most emoji take two columns, and combining
  marks and control characters take none, so a program can align text and
  place the cursor after it. [#3437]
- Write raw bytes to stdout and stderr with `env.stdio.outb()` and
  `env.stdio.errb()`, preserving NUL bytes and invalid UTF-8. Text output uses
  `env.stdio.out()` and `env.stdio.err()`. [#3314]
- Write the full string passed to `env.stdio.out()`, including embedded NUL
  bytes and all text after them. [#3299] [#3317]
- Improve `bytes` slicing and `bytes`/`bytearray` case conversion by exposing
  runtime allocator guarantees to the C compiler, allowing it to keep buffer
  pointers in registers and vectorize loops. [#3293]
- Construct `bytes` from integer iterables with fewer allocations by writing
  directly into the byte buffer instead of first building a list. Integer
  arrays use unboxed copying, collections supply an initial size, and other
  iterables grow the buffer as needed. Collection conversions to `bytes` and
  `bytearray` use the same construction path, and invalid byte values raise
  `ValueError` as soon as they are read. [#3371]
- Speed up `std.diff` comparisons with many unique matching lines while
  preserving diff output. [#3406]
- Avoid allocating a new string or byte buffer when case conversion leaves
  it unchanged, or when joining zero or one item. Several unchanged `bytes`
  padding and replacement operations also reuse their input. [#3414]
- Speed up `str.replace()` for single-byte search strings, including ASCII
  delimiters in Unicode text. A replacement count of 0 now returns without
  scanning the input. [#3373]
- Speed up JSON encoding and decoding and avoid retaining temporary documents
  by using ordinary C allocation for yyjson work data and freeing each document
  before returning. Encoding NaN or infinite floats now raises `ValueError`
  instead of crashing, allocation failures raise `MemoryError`, and extremely
  large numbers are no longer truncated during parsing. [#3255] [#3264]
- Free temporary JSON encoding and decoding data and XML decoding data even
  when building the result raises, preventing memory leaks on allocation
  failure. XML text and attribute allocation failures now raise `MemoryError`
  instead of crashing. [#3276]
- Decode XML CDATA sections larger than 10 MB with `std.xml.decode()`, up to
  libxml2's 1 GB limit. The maximum element nesting depth also increases from
  256 to 2048. [#3353]
- Format the full `u64` range correctly with `hex()` and `bin()`, instead of
  treating values above the signed 64-bit maximum as negative. For example,
  `hex(u64(18446744073709551615))` returns `"0xffffffffffffffff"`. [#3388]
- Parse and convert integers correctly on Windows across the full 64-bit
  range, including negative strings, signed minimum values, and conversions
  between scalar types and `bigint`. Out-of-range `int` and narrow signed
  conversions raise `ValueError` instead of accepting truncated values.
  [#3420]
- Fix parsing negative integer strings whose digit count exactly matches the
  parser's chunk size, including fixed-width integer constructors, and fix
  `bigint` `&`, `|`, and `^` results for negative operands. [#3246] [#3247]
- Return `0` for `bigint` right shifts that discard the entire value, such as
  `bigint(5) >> 64`, instead of crashing. Right shifts of negative values
  continue to truncate toward zero. [#3319]
- Call `len()` and iterate over a `bytearray` in generic functions constrained
  by `Container[int]` without crashing through uninitialized protocol
  witnesses. [#3361]
- Make `file.FS.rmtree()` remove the requested directory as well as its
  contents. Child symlinks are removed without following them; missing paths
  and other operating-system errors remain ignored. [#3366]
- Reduce allocation in `file` operations by keeping temporary filesystem
  requests on the C stack instead of the GC heap. This covers file reads and
  writes, directory operations, and file metadata queries. [#3385]
- Hash bounded numeric types, complex values, and immutable sets directly,
  avoiding most of the allocation and runtime overhead of stateful hashing.
  Hashing user-defined values, including dictionary and set operations, now
  keeps the temporary hasher on the stack instead of allocating it on the GC
  heap. [#3244] [#3290]

### Runtime
- Deliver timers set by one message in due-time order even when the message
  runs long enough that the timers are already overdue when queued. Timers
  with the same due time keep the order in which they were set. [#3446]
- Persist newly constructed actors with their parent's database transaction
  before it returns or awaits, even when no message is sent to the new actor.
  [#3442]
- Fix cases where unreachable actors never ran their `__cleanup__` methods,
  including after timers and uncaught exceptions. Idle workers no longer keep
  actors alive through stale pointers, and cleanup messages sent between
  continuations no longer wait for an actor that may never run again. Growing
  the timer queue also releases the old storage so it cannot retain actors
  through messages that have already fired. Optimized builds also clear
  stale register pointers before waiting for I/O, allowing cleanup without
  waiting for the worker to process another message. The collector no longer
  treats its memory-mapping hint as a root pointer, which could keep
  unreachable actors alive on Linux. [#3394] [#3435] [#3438] [#3447]
- Start reliably on Linux with unlimited or oversized stack limits, and
  avoid worker stack overflows during deeply nested XML decoding. Threaded
  builds use at least 16 MiB per worker and honor larger main-thread stacks
  up to 64 MiB. The same default applies to GC helper threads on glibc Linux.
  Worker creation failures report an error instead of hanging at startup.
  [#3399]
- Reduce allocation when boxing `int` values from -5 through 256 by reusing
  static objects. Restore repeated references to boxed scalars correctly
  during deserialization, including fixed-width integers. [#3398]
- Enable process instruction and cycle counters with `--rts-perf` and read
  them through `env.rts.perf_stats()`. `acton test perf` and `acton test scale`
  enable counters automatically; child processes need their own option.
  Unsupported or unavailable hardware measurements are `None`. [#3399]
- Reduce long garbage-collection pauses on large heaps with opt-in
  generational collection. Minor collections collect young objects, and
  parallel marking runs in steps with the program stopped. Select
  `"gc_mode": "generational"` in `Build.act` or
  `ACTON_GC_MODE=generational` at startup; ordinary full-heap collection
  remains the default. `ACTON_GC_PAUSE_MS` sets the marking time target per
  step (50 ms by default, 0 for one stop per collection). Stopping threads
  and finishing a collection can exceed that target. `env.rts.gc_info()`
  reports the active mode and pause target. [#3390]
- Reduce allocation overhead and memory use by disabling GC object end padding
  by default: a 16-byte object now occupies 16 bytes instead of 32. Across nine
  of ten benchmark loads on x86_64 Linux and an M1 Mac, this used 6% to 24%
  less CPU time and 7% to 46% less peak memory than padded allocations.
  Results depend on the workload: binarytrees used 1.2% more CPU time, and
  merkletrees at depth 19 used 22% more peak memory. Restore padding with
  `"gc_no_end_padding": "false"` in `Build.act`. [#3318]
- Serialize boolean and narrow integer values using only their own bytes,
  avoiding reads beyond their storage and copies of adjacent fields into
  serialized data. [#3318]
- Keep memory freed by `env.rts.gc()` mapped for reuse, avoiding page faults
  when subsequent allocations reuse it. The call still runs a full collection;
  free blocks return to the operating system after remaining unused over
  several collections. [#3347]
- Reduce out-of-memory failures in memory-limited programs by sizing the GC
  heap from the smallest of physical memory, Linux cgroup limits, and an
  explicit limit. Allocation between collections shrinks as live data
  approaches a ceiling at 75% of that limit, down to 10% of live data. The
  ceiling is a target rather than a hard cap. Set an explicit limit with
  `gc_memory_limit` in `Build.act` or `GC_MEMORY_LIMIT` at startup, for example
  `GC_MEMORY_LIMIT=4G`. Set `gc_heap_ceiling_percent` or
  `GC_HEAP_CEILING_PERCENT` to `0` to restore stepwise heap growth.
  `env.rts.gc_info()` reports the active limit and ceiling. [#3312]
- Avoid crashes and unnecessary heap growth around thread shutdown and
  concurrent garbage collection. On Linux, thread exit and cancellation no
  longer leave collection permanently disabled. Incremental collection no
  longer scans unmapped thread stacks or heap blocks, preventing macOS
  `SIGBUS` crashes. Forked children no longer free live objects because of
  inherited mark counts. Also fix collector thread-suspension deadlocks
  involving glibc, macOS deadlocks when logging time-limit stops with
  `GC_PRINT_STATS`, and crashes in collector assertion builds.
  `GC_FULL_FREQUENCY=0` now makes every incremental collection a full one.
  In generational mode, an exiting thread waits until no collection is in
  progress. [#3320] [#3339] [#3394]
- Reduce garbage-collector CPU time and metadata size by storing marks as
  packed bits by default. Measured workloads on an Apple M1 and a Ryzen 9
  5950X used 2% to 14% less CPU time and 3% to 6% less peak memory than with
  mark bytes. Set `"gc_use_mark_bits": "false"` in `Build.act` to restore
  mark bytes; `env.rts.gc_info()` reports the layout as `mark_bits`.
  [#3308]
- Start more runtime workers under low open-file soft limits by raising the
  limit to the hard limit on Unix, capped at `kern.maxfilesperproc` on macOS.
  This removes the roughly 125-worker ceiling imposed by macOS's default
  soft limit of 256. Child processes inherit the raised limit; lower the hard
  limit to retain a smaller cap. The database client now supports higher
  descriptor numbers through `poll()`. [#3311]
- Prevent crashes during distributed database startup with `--db` when
  garbage collection runs before the seed host names are used. Log and skip
  unresolvable seed hosts so the client can try the remaining seeds instead
  of crashing. [#3321] [#3338]
- Resolve distributed-database host names safely during concurrent lookups
  by copying per-call results instead of relying on shared resolver state.
  Database connections continue to use IPv4. [#3362]
- Restore actor databases after interruption during root actor initialization
  without crashing when the saved bootstrap continuation resumes. Initial
  environment state, the root actor, and the first message are now saved
  together, so interruption during environment setup also resumes correctly.
  [#3305] [#2768]
- Save database rows containing long strings or byte buffers without
  overflowing the buffer used for debug output. Row formatting now runs only
  when runtime debug logging is enabled, avoiding unused work on ordinary
  database writes. [#3306]
- Let background shell jobs exit normally instead of stopping with `SIGTTOU`
  when they have not changed terminal settings. The runtime now restores
  terminal settings only after `env.stdio.set_stdin()` has changed them.
  [#3304] [#3317]
- Improve concurrent actor scheduling with per-worker ready queues, reducing
  contention on the shared queue. On an M4 Pro with eight workers, paired-actor
  and token-ring benchmarks ran about 20 to 25 times faster than with the
  shared-queue scheduler. Pipeline, fleet-load, and hot-server benchmarks took
  43% to 65% less time with eight workers. Idle workers steal queued actors,
  while busy workers rebalance queues using actor wait times. Actors pinned
  to a worker keep their affinity. RTS monitor output includes local queue
  lengths and work-stealing and balancing counters. [#3291]
- Reduce message-scheduling overhead by accessing the worker context and
  current actor directly instead of through pthread keys. With eight workers,
  five scheduling benchmarks took 7% to 18% less time on an M4 Pro and 2% to
  11% less time on a Ryzen 9 5950X than with the previous runtime. [#3294]
- Start reliably on machines with many CPUs by capping automatic worker
  selection at the configured limit (255 by default), preventing out-of-bounds
  access on machines with more logical CPUs. Also remove unused CPU-mask setup
  that could fail at startup on Macs with 32 or more CPUs. [#3295] [#3297]
- Inspect how long ready actors wait to run through RTS monitor logs,
  sockets, `--rts-mon-on-exit`, or `env.rts.worker_stats()`. Workers report
  counts, total and maximum wait times, and a histogram. Monitor output uses
  microseconds; API counters use nanoseconds. Wait statistics are collected
  only when monitor output is enabled; `waits_enabled` reports whether
  collection is active. [#3287] [#3399]
- Reduce garbage-collection work for numeric-heavy programs by allocating
  boxed scalars, ranges, and `bigint` digits as pointer-free objects and by
  prefetching only objects that the collector will scan. [#3248] [#3250]
  [#3251]
- Update the bundled garbage collector to newer upstream code with fixes that
  avoid treating stale thread-context data as live pointers, prevent
  cancellation from leaving exiting threads registered, recover from stale
  stack faults on Windows when external threads are registered, and reduce
  allocation, marking, heap-walk, and sweeping overhead. Also fix collection
  after `fork()`, allow allocation retries while collection or heap growth
  makes progress, and restart heap scanning after mark-stack overflow.
  Discard pending scans of explicitly freed large objects during generational
  collection before their storage is reused. [#3253] [#3259] [#3312] [#3394]
- Keep objects reachable from an actor's `__cleanup__` alive when marking
  overflows the GC mark stack, preventing incorrect results or crashes during
  cleanup. Grow the mark stack without dropping work when the collecting
  thread marks alone, and reuse claimed stack slots during parallel marking
  to avoid unnecessary overflows and heap rescans. Parallel marking also grows
  its shared work ring when it fills, avoiding a slow single-threaded rescan of
  the heap. GC mark-stack event logging also avoids C-library lock deadlocks
  while other threads are stopped. [#3272] [#3348]
- Reduce collection and allocator overhead for growing or multithreaded heaps.
  Acton now uses 16 KiB heap blocks, serves objects up to 2 KiB from thread-local
  free lists, and sets the allocation budget to 250% of live data plus roots,
  reduced as the heap approaches its memory ceiling. Thread-local free lists
  now refill with up to 16 heap blocks per allocator-lock acquisition, reducing
  lock contention. These defaults trade higher memory use for throughput. The
  `Build.act` settings can restore 4 KiB blocks, the 384-byte thread-local limit,
  the 67% allocation budget, and single-block refills. When memory-based sizing
  is disabled, the heap grows by up to a quarter at a time, with fixed 16 MiB
  growth also configurable. Lower the allocation budget with
  `gc_alloc_budget_percent` in `Build.act` or `GC_ALLOC_BUDGET_PERCENT` at
  startup. [#3243] [#3265] [#3267] [#3270] [#3307] [#3312]
- Reduce GC coordination overhead for small mark phases by choosing the number
  of participating markers from estimated scan work, using one marker per
  4 MiB by default. Configure `gc_bytes_per_marker` in `Build.act` or
  `GC_BYTES_PER_MARKER` at startup; `0` restores full marker participation.
  The initial mark stack also grows to 4,194,304 entries, while Windows keeps
  1,048,576, reducing slow overflow recovery on large heaps. Both settings
  are reported by `env.rts.gc_info()`. [#3268] [#3269]
- Prefer performance cores when sizing the default GC marker pool on macOS
  and Linux. Include efficiency cores as needed to count at least 40% of
  logical CPUs before applying the 16-marker cap; `GC_MARKERS` and
  `GC_NPROCS` retain explicit control. Linux processor discovery also reads
  all CPU entries in `/proc/stat`, avoiding undercounts on machines with many
  CPUs or large uptime counters. [#3296]
- Upgrade the bundled Mbed TLS library to the 3.6.7 LTS release while retaining
  Acton's allocator hooks and non-Windows thread locking. [#3263]
- Upgrade the bundled libuv library to 1.53.0 with fixes for DNS hostnames,
  child descriptor remapping, and inherited nonblocking descriptors. Child
  processes also remain reliable when spawned during concurrent garbage
  collection. [#3266]
- Reduce exception-handling overhead by keeping ordinary `try` frames on the
  C stack instead of allocating them on the GC heap. On macOS, also avoid
  unnecessary signal-mask saves and restores around `try` blocks and raised
  exceptions. [#3240] [#3275]
- Access runtime worker statistics atomically, removing data races between
  worker updates and monitoring through `env.rts.worker_stats()`. [#3234]
- Reduce per-message statistics bookkeeping by reusing each worker's
  statistics entry, and use consistent 64-bit counters, worker indices, and
  timing values across platforms, including Windows. [#3279] [#3281]
- Send garbage-collector errors to stderr on Windows and terminate
  immediately with exit code 3 on fatal collector errors, avoiding dialogs
  that leave unattended programs waiting. [#3390]
- Read the number of file descriptors the process has open, and the most it
  may have open, with `env.rts.fd_stats()` instead of listing
  `/proc/self/fd` or `/dev/fd` or parsing `/proc/self/limits`. On macOS the
  limit includes the `kern.maxfilesperproc` cap that the kernel enforces. On
  Windows the count is the number of handles of the process, of every kind,
  and the limit is `None`. [#3434]

### Packages & Distribution
- Install stable Homebrew releases from prebuilt tarballs for macOS and Linux
  on ARM64 and x86_64, without installing GHC or Stack to build the compiler.
  Homebrew also installs Bash, Zsh, and Fish completions generated by `acton`;
  `--HEAD` builds still compile from source. [#3316]
- Install fetched dependencies into the cache only once the copy or extraction
  is complete, preventing interrupted installs from leaving partial packages.
  Concurrent builds can install the same dependency without conflicts. [#3325]

### Documentation
- Update the C extension guide with string and bytes buffer ownership rules
  and a zlib example that preserves embedded NUL bytes and tracks full output
  lengths when processing large buffers. [#3192] [#3448]
- Document `raise` expressions in the language guide, and add actor-startup
  migration patterns for declarative validation, callback cycles, operational
  setup, and tests to the compiler developer guide. [#3442]
- Document type aliases in the language guide, including parameterized and
  protocol-constrained aliases, imports, and recursive definitions. [#3396]
- Document that `del d[key]` does nothing when a dictionary key is missing,
  so callers do not need a membership check before deleting. [#3381]
- Update the compiler developer guide to describe the compile pipeline,
  incremental builds, project and dependency discovery, and cached module
  interfaces, plus protocol witness sharing. Explain output freshness,
  shared-dependency build locks, and stable generated headers. [#3325]
  [#3354] [#3457] [#3459]
- Document module initialization and the C extension `__ext_init__` contract.
  The hook sets up C state before the module initializes its imports, classes,
  and module-level values; it must not call Acton code or construct objects
  of Acton classes. [#3345]
- Document generator expressions and `flatmap()`, including lazy evaluation,
  capture timing, purity requirements, and callback behavior. [#3242]

### Testing & CI
- Add `t.random`, a source of random numbers on `testing.SyncT`, `AsyncT` and
  `EnvT` that implements `Random`. Each run of a test draws from a generator
  with a new seed. When a run that drew from it fails, `acton test` runs the
  test three more times with that seed, shows the seed and how many of those
  runs failed the same way, and prints the `acton test --seed` command that
  runs the test with the seed again. Tests that draw from `t.random` run every
  time instead of reusing a cached result. [#3424]
- Run online package tests in separate Linux and macOS CI jobs with
  authenticated GitHub API requests, reducing rate-limit failures and allowing
  network failures to be retried without rerunning the full test suite. [#3413]
- Avoid listen-port collisions in network tests and the HTTP benchmark by
  using automatically assigned ports and waiting for listener readiness.
  [#3417] [#3418] [#3429]
- Stabilize GC page-reuse and terminal-restoration tests, and save compiler
  logs and process diagnostics when watch subprocess tests fail. Run actor
  cleanup tests in optimized builds, and retry TLS test connection attempts
  that time out before reaching the handshake they are testing. [#3422]
  [#3430] [#3443] [#3445]
- Check runtime and C-extension pointer stores with `acton test --gc-check`.
  Tests run in generational mode with frequent collections and short marking
  steps, bypassing cached test results and failing when the checker detects
  a missing write barrier. CI also runs runtime and library tests with the
  checker. [#3390]
- Calculate non-GC memory changes in `acton test` with signed samples,
  avoiding overflow when resident memory is smaller than GC-managed memory.
  Errors during test setup or result processing now report the original
  exception and complete the test instead of waiting for a timeout. [#3370]
- Preserve expected snapshots and legacy golden files in `utils/perf_compare`
  comparisons, giving both compilers identical test inputs and including those
  inputs in benchmark hashes. [#3354]
- Cover types and protocol extensions reached through transitive imports in
  compiler regressions, including cached modules and dependency APIs. [#3352]
- Render tables in Webex merge notifications as aligned text in code blocks,
  preserving other Markdown and existing code blocks. [#3351]
- Rebuild `acton.now`, `www.acton-lang.org`, and `acton.guide` after guide
  source changes. Dispatch each rebuild independently so a failed trigger does
  not cancel updates to the other sites. [#3395]
- Let `compiler-bench --pipeline` measure both frontend and backend work for
  ordinary modules instead of failing after the frontend measurement. [#3325]
- Build and test the external `actonlang/textfsm`, `stratoweave/actsnmp`,
  and `stratoweave/http-router` packages in CI with the newly built Acton
  package. [#3340] [#3416] [#3466]
- Treat a nonzero test-process exit as an error even if the test already
  reported success. `acton test` returns exit code 2 and includes the error in
  text and JSON summaries; ordinary assertion failures still return 1. [#3324]
- Let `acton test perf` report at least one measured sample when calibration,
  warmup, or a slow benchmark body exceeds `--time`, instead of failing before
  measurement. Git comparisons also complete at least one measured pair.
  The time budget is a target, and the performance-test watchdog now allows
  at least 30 minutes per process; `t.timeout()` can extend it. [#3309]
- Select the Command Line Tools linker in macOS CI so it matches GHC's SDK,
  avoiding build failures when runners ship newer Command Line Tools than the
  default Xcode. [#3283]
- Mirror the maintained Acton programs from the Programming Language
  Benchmarks suite and test their expected output in CI, keeping the published
  benchmark programs working as the compiler evolves. Add faster alternative
  implementations for five programs using reusable buffers, arrays, bitsets,
  and periodic state rescaling, plus array-based and parallel versions of
  fannkuch-redux. [#3257] [#3261] [#3273]
- Allow slow unit, asynchronous, and environment tests to extend their
  watchdog deadline with `t.timeout(seconds)` while keeping the deadline
  anchored to the original test start. [#3245]

### Compatibility Notes
- Adapt an `action` explicitly when an API expects a `proc` callback:
  use `proc lambda x: callback(x)` to wait for its result, or `async callback`
  when the callback should return a `Msg`. Implicit action-to-proc conversion
  is no longer accepted. [#3471]
- Public actor interfaces reject `mut` and `proc` callback types, including
  in constructor parameters and method arguments or results. Use `pure`,
  `com`, or `action` callbacks, or keep procedural helpers private. [#3471]
- C extensions: `actBytesFromCString()` and `actBytesFromCStringLength()`
  now borrow immutable input, matching the `actStrFromCString` constructors.
  Keep borrowed buffers alive for the result's lifetime. For temporary,
  mutable, or externally freed buffers, use `actBytesFromCStringCopy()` or
  `actBytesFromCStringLengthCopy()`; strings have corresponding `Copy`
  variants. Length variants preserve embedded NUL bytes and take `int64_t`
  counts. Borrowed strings still require a final NUL terminator; borrowed
  bytes do not. Replace removed `to$str`, `to_str_len`, and `toB_str` with
  the copying string constructors, and `to_str_noc` with
  `actStrFromCString()`. Replace `to$bytes` and `to$bytesD_len` with copying
  bytes constructors, and `actBytesFromCStringNoCopy` and
  `actBytesFromCStringLengthNoCopy` with the unadorned names. [#3448]
- Move executable actor-body setup, including loops, conditionals, mutation,
  and calls that wait for replies, into `__startup__`. Keep actor-body
  initializers declarative, with `pure` or `com` effects, and initialize each
  name only once. Use immutable values for dependencies between initializers;
  mutable actor fields cannot be read during construction. Startup takes no
  arguments and returns `None`; its public signature is `action() -> None`,
  while its implementation may use `proc`. Construction schedules startup
  automatically once initialization succeeds. A `__startup__()` call as the
  last statement of an actor body is still accepted during migration and has
  no effect when the actor defines `__startup__`.
  Class, protocol, extension, and module bodies also reject executable statements
  outside their permitted declarations and bindings. [#3442]
- Replace `local_address()` and `local_port()` on `net` listeners and
  `std.syslog` servers with `endpoint().address` and `endpoint().port`.
  On connections, use the corresponding fields of `endpoints()` instead of
  individual address getters. Replace `on_listen_error` on HTTP(S) listeners
  with `on_listen`, which receives the listener and `None` on readiness or an
  error on failure. [#3444]
- Replace `env.stdio.is_tty()` with `env.stdio.stdout_is_tty()`.
  `stdin_is_tty()` and `stderr_is_tty()` check the other two streams. [#3421]
- Update HTTP and HTTPS server handlers to pass `bytes` response bodies to
  the `respond` callback, `send_response()`, and `std.http.build_response()`.
  For text, use `respond(200, {}, text.encode())`; update explicit callback
  signatures from `str` to `bytes`. [#3403]
- Replace imports of `acton.rts` and calls taking `env.syscap` with methods
  on `env.rts`; `Env.syscap` is removed. For example,
  `acton.rts.get_gc_info(env.syscap)` becomes `env.rts.gc_info()`.
  Heap and allocation statistics move to `gc_stats()`, resident memory
  to `process_stats()`, `rts_stats()` to `worker_stats()`, and
  `perf_snapshot()` to `perf_stats()`. Enable hardware counters with
  `--rts-perf` instead of `ACTON_TEST_PERF=1`. [#3399]
- Update C extensions for changed builtin helper names and container layouts.
  Dictionaries and sets now retain their `Hashable` witness, so
  `B_dictD_setitem()` and `B_dictD_get()` no longer take it as an argument.
  `list` and `ilist` helpers now use `B_list_base_*`; `str`, `bytes`,
  `bytearray`, `bigint`, and `complex` helpers use `B_<type>_*` names. [#3391]
- C extensions that store GC pointers in existing GC objects must use
  `ACTON_STORE` or `ACTON_WBAR`, and call `ACTON_WBAR_RANGE` before bulk
  copies or moves, to keep referenced objects alive in generational mode.
  Use `acton_malloc_rescanned()` for GC objects whose pointer fields native
  libraries update without barriers. [#3390]
- Remove `gc_dirty_tracking_backend` from `Build.act`; the collector now
  uses manual write barriers instead of `mprotect`, `soft_dirty`, or
  `userfaultfd`. `env.rts.gc_info()` drops `configured_backend` and
  reports `mode` as `"ordinary"` or `"generational"`; use `pause_target_ms`
  to inspect the marking time target. [#3390]
- Targets without thread support, including WebAssembly, can no longer
  build with the bundled collector. [#3390]
- Replace `parse_message()`, `parse_request()`, and `parse_response()` in
  `std.http` with one `MessageParser` per connection. Call
  `feed(data)`, check `error`, and convert completed messages with
  `request_from_message()` or `response_from_message()`. For responses, use
  `MessageParser(responses=True)` and record each request with
  `expect_response(method)`. Malformed or conflicting message framing now
  closes HTTP connections. [#3335]
- Move environment-variable calls from `env` to `env.vars`, including
  `getenv`, `setenv`, `unsetenv`, and their byte variants.
  `env.stdout_write(s)` becomes `env.stdio.out(s)`; call `stdin_install`,
  `set_stdin`, and `stdout_is_tty` on `env.stdio` as well. Output and `env.exit()`
  go to separate actors, so wait for output with
  `await async env.stdio.out(s)` before calling `env.exit(...)`. Shutdown is
  asynchronous; code after `env.exit(n)` can still run, and awaiting the exit
  call does not wait for work in other actors. Await required output or cleanup
  before requesting exit, and return or branch after an error exit to avoid
  running success code. [#3317] [#3365] [#3421]
- Replace `process.Process(...)` and `process.RunProcess(...)` with
  `env.process.spawn(...)` and `env.process.run(...)`. The `process` module
  is removed; drop `ProcessCap` construction and the capability argument.
  [#3315] [#2768]
- C extensions and libraries that keep GC objects alive only through pointers
  just past their end must enable `"gc_no_end_padding": "false"` in
  `Build.act` or retain a pointer into the object. End padding is now disabled
  by default. [#3318]
- `Env` and its environment service actors can only be created by the runtime.
  Pass the supplied `env` or individual services to code that needs them.
  [#2768]
- Recreate persistent actor databases when upgrading to the new closure code
  generation and environment bootstrap, which change actor layouts, class
  identities, and registration order used by saved snapshots. [#3262] [#2768]
- `Hashable.hash` implementations must use the supplied hasher only during
  the call. Storing it, capturing it in a closure, or passing it to code whose
  lifetime behavior the compiler cannot verify is now rejected. Forward it
  to field hash methods or checked top-level helpers instead. [#3290]
- Custom allocators installed with `acton_replace_allocator()` must return
  fresh storage from allocation and string-copy callbacks. Reallocation
  callbacks may still return the original block. [#3293]
- Compiled regular-expression `Pattern` objects do not yet support restoration
  from the actor database; recreate them from their pattern strings. [#3278]
- C extensions using `$PUSH()` or `$PUSH_BUF()` must now declare a local
  `struct JumpBuf frame` and pass `&frame`. Ordinary `try` blocks now use C
  stack space, so deep recursion through them can exhaust the worker stack
  sooner. [#3275]
- Nullable parameter types no longer make arguments optional. Add an explicit
  `=None` where omission is intended. Default expressions also cannot depend on
  another parameter or capture an enclosing local name. [#3211]
- Boxed scalars are now allocated in pointer-free memory, so a pointer cast to
  an integer and stored in a boxed `int` no longer keeps its target alive. C
  extensions must retain such references in collector-scanned storage.
  [#3250]

## [0.31.0] - 2026-10-08

This release brings major performance improvements across the compiler,
runtime, and standard library. Iteration is faster, many operations allocate
less, and actor scheduling and timers have lower overhead. Acton now uses its
own fork of the Boehm garbage collector, with performance improvements and
opt-in tuning options. The release also adds immutable collections, compact
numeric and bit containers, and a `matrix` module, alongside better performance
tools, cleaner project builds, and many other fixes and improvements.

### Notable changes

#### Faster programs

Iteration now ends through ordinary control flow: `next()` returns a `maybe`
value instead of throwing an exception at the end. This makes some
iteration-heavy applications more than twice as fast. Range loops, numeric
conversions, hashing, and builtin operations allocate less, while actor
scheduling avoids unnecessary queue and synchronization work. Linux and macOS
now wait for timed messages on kernel timers instead of spinning, reducing CPU
time for timer-heavy workloads by more than 90%.

#### Garbage collection

Acton now uses its own fork of the Boehm garbage collector, with improvements
to parallel marking, thread-local allocation, and memory tracking. Improved
defaults apply automatically, while opt-in options let applications tune heap
growth, allocation budgets, mark storage, and dirty-page tracking through
`Build.act`. `acton.rts.get_gc_info()` reports the active mode and settings to
help inspect and compare configurations.

Linux and macOS applications can also choose mimalloc for C and native-library
allocations. This is separate from garbage collection of Acton objects.

#### Performance benchmarks: `acton test perf`

`acton test perf` measures individual benchmarks at a fixed or calibrated
workload size. Reports include timing, allocation and memory use, GC statistics,
and optional hardware counters. Benchmarks mark their measured operations with
`t.loop()`, so setup and cleanup around the loop do not count toward operation
time or allocation totals.

Measurements can be compared with a saved report or another Git revision. For
example, `acton test perf --name my_test --compare git:main` builds both project
versions and measures `main` against the current working tree, including
uncommitted changes, at a shared workload size. Runs use fresh processes and
balanced pairs to reduce noise. Both versions use the running compiler and
runtime; `utils/perf-compare` supports measuring changes to the compiler,
runtime, or builtins themselves.

#### Scaling studies: `acton test scale`

`acton test scale` shows how a benchmark's cost grows with its workload. The
benchmark defines what scale means, such as the number of elements to sort,
and reads the chosen size with `t.scale()`. As with performance benchmarks,
only the body of the `t.loop()` loop contributes to operation time and
allocation totals.

The study increases the scale, usually doubling it, and measures each size in
fresh processes until the observed growth settles over a broad range or a time
or memory limit stops it. The report shows a table of growth between sizes and
terminal charts of time, time per unit of scale, and allocated bytes.

A study can be compared with a saved study or a Git revision. By default,
`acton test scale --compare git:main` measures `main` and the current working
tree at the same completed workload sizes and overlays their curves. Explicit
end bounds allow both versions to explore independently.

#### New collections

Immutable `ilist`, `idict`, and `iset` values provide collection APIs without
mutation, with `freeze()` converting mutable collections into their immutable
forms. `array`, `bitarray`, and `bitset` offer compact storage for numeric and
Boolean workloads, while `matrix` adds numeric matrices with views that share
the underlying storage.

### Language
- Add `after now delay: call()` for delays that start when the statement runs,
  such as retry backoffs and pauses between requests. Plain `after` continues
  to use the current message's scheduling baseline, keeping periodic work on a
  steady schedule and catching up after stalls. [#3162]
- Add first-class immutable collection types by splitting collection protocols
  into read-only and mutable parts. `IIndexed`, `ISliceable`, `ISequence`,
  `IMapping`, and `ISet` expose access without mutation; `ilist`, `idict`, and
  `iset` implement these read-only protocols, while `list`, `dict`, and `set`
  add the corresponding mutation operations. The generic `Freeze[A]` protocol
  and `freeze()` consume mutable collections into their immutable forms, with
  hashable `iset` values usable as dictionary keys or nested sets. [#3122]
  [#3152]
- Make augmented assignment use mutating protocol methods when a type overrides
  them. `set` applies `|=`, `&=`, `-=`, and `^=` in place; `list` and
  `bytearray` apply `+=` and `*=` in place; and `bitset` and `bitarray` update
  their packed storage and size. Aliases observe these changes, while immutable
  types retain value semantics and `sum()` leaves mutable start values
  unchanged. [#3226] [#3230]
- End iteration through ordinary control flow instead of exceptions.
  `Iterator.__next__()` and `next()` now return `maybe[A]`, using `just(value)`
  for items and `nothing()` for exhaustion. This makes some iteration-heavy
  real-world applications more than twice as fast. [#3137]
- Treat `mut` and `pure` effects as temporarily interchangeable, allowing APIs
  written with either effect to compose while immutable local mutation rules
  are being redesigned. [#3084]

### Compiler & Build
- Compile direct synchronous `for` loops over `range()` without allocating the
  range object on the heap, and pass statically known range bounds as unboxed
  integers. Nested range loops keep their private iterators in stack storage,
  while range values that may escape the loop remain heap allocated. [#3189]
  [#3224]
- Compile fixed tuple-literal assignments into scalar temporaries and stores,
  avoiding a temporary tuple allocation while preserving left-to-right
  evaluation and simultaneous-assignment semantics. [#3223]
- Compile conversions between statically known fixed-width numeric types
  without boxing, while retaining range checks for narrowing conversions, and
  keep builtin sequence indices unboxed across lookup and mutable operations
  where supported. The reported `nsieve 12` benchmark fell from 4.2 seconds to
  1.9 seconds. [#3177]
- Generate allocation-free code for explicit `next()` and `__next__()` calls
  even when producing and consuming the result are separated or the result is
  tested inside a larger condition, while preserving ordinary `maybe` values
  when they are passed elsewhere. [#3164]
- Compile protocols that inherit another protocol with fixed type arguments
  without passing those type arguments to the wrong witness constructor, fixing
  C generation for nested protocol inheritance. [#3098]
- Keep imported protocol witnesses in import and definition order, so broad
  imported extensions no longer override more specific builtin witnesses and
  change inferred types. [#3198]
- Reuse statically known witnesses reached through multiple inherited
  protocols instead of constructing them repeatedly, including for list
  indexing and mutation. This makes affected benchmark programs run at three
  to six times their previous speed. [#3155]
- Compile augmented `<<=` and `>>=` assignments with an `int` shift count for
  types such as `bigint`, matching the right-hand type accepted by ordinary
  shift expressions. [#3158]
- Type check augmented `^=` assignments for builtin and user-defined `Logical`
  types instead of crashing the compiler. [#3163]
- Stop passing project-only module selection options to distribution packages
  such as `std`, eliminating spurious Zig `invalid option` messages in verbose
  build output and manually run build commands. [#3168]
- Allow Zig to use the active macOS SDK again with current macOS 26 Command
  Line Tools instead of forcing its bundled headers through an obsolete
  compatibility workaround. [#3029]
- Preserve unchanged generated root stubs and Zig build files when their
  contents match, avoiding timestamp-only rewrites that invalidate otherwise
  reusable warm-build output. [#3099]

### CLI & Project Workflow
- Generate `build.zig` and `build.zig.zon` under `out/zig/` instead of the
  project root, keeping generated build files out of source trees and removing
  the need for project-specific ignore rules. Files left in project roots by
  earlier versions are no longer used and can be deleted. [#3166]
- Select an Acton project within a dependency archive with `subdir` in
  `Build.act` or `acton pkg add --subdir`, so monorepos can provide multiple
  packages from one archive while preserving sibling path dependencies.
  Package upgrades retain the selection, and local overrides point directly to
  the selected project root. [#3153]
- Allow applications to pass literal Zig build options through `build_options`
  in `Build.act`, including GC mark layout, dirty-page tracking backend, and
  page-hash table size controls. The root application's choices apply across
  its build, invalidate cached tests when changed, and are recorded with
  performance results. Explicit Linux backends fail instead of silently
  falling back when unavailable. [#3140] [#3146]
- Add GC build options for heap growth and allocation budgets, heap block and
  mark-stack sizes, parallel range stealing, thread-local allocation, object
  end padding, and moved `GC_realloc` storage. Acton now defaults to range
  stealing, a larger initial mark stack, immediate thread-local free lists,
  and collector-reclaimed small realloc copies; each default can be restored
  to the previous behavior in `Build.act`, with runtime environment overrides
  where supported. [#3212]
- Allow Linux and macOS applications to select mimalloc for ordinary C and
  native-library allocation with `build_options = {"malloc": "mimalloc"}`.
  The system allocator remains the default, and the option does not replace
  Boehm GC or change Acton object lifetimes. [#3188]
- Allow Linux applications to set `gc_disable_thp` in `Build.act` to keep GC
  memory on ordinary pages, including newly allocated and reused heap memory.
  The updated bundled collector applies the setting without changing the
  default page policy. [#3142] [#3143]
- Add dependency `follows` declarations in `Build.act` so a project can import
  a package selected through another dependency, while requiring every directly
  imported package to be declared by the importing project. [#3091]
- Limit `acton test --module` and `--name` builds to selected modules and their
  imports, including list and watch modes, so focused test runs avoid compiling
  unrelated test modules and ignore production `libraries` groups. [#3086]
- Refresh dependency build files even when selected test builds do not compile
  sources from that dependency, so switching from a full build to `acton test
  --module` or `--name` does not leave stale modules in Zig build plans.
  [#3097]
- Stop obsolete `acton test --watch` compiler and test process groups on
  cancellation or rebuild completion, carry pending edits into the next
  generation, and avoid running stale tests after a failed final compile.
  [#3088]
- Report phase timings with `--timing` for build planning, Acton compilation,
  build preparation, Zig work, and test execution/cache handling, including
  watch mode and Zig cache summaries. [#3085]

### Runtime & Standard Library
- Add compact fixed-size containers for numeric and Boolean workloads:
  `array[int]` and `array[float]` store unboxed values, `bitarray` packs Boolean
  values, and `bitset` represents bounded sets of non-negative integers. The
  new `matrix` module provides fixed-size numeric matrices. Rows and columns
  are mutable `vector_view` values, and rectangular, transposed, and reshaped
  views are matrices; all views share storage with the original. [#3202]
- Reduce scheduler overhead and prevent lost wakeups when many runtime workers
  are active. Workers keep short runs of ready work on the same actor to avoid
  repeated queue operations and core migration, while yielding when other
  actors wait. They also avoid the global sync-pause mutex when no pause is
  requested, wait longer between retries on contended ready-queue spinlocks,
  and use matching memory fences to keep newly queued actors from being left
  asleep on Arm, including pinned-actor and synchronized-pause wakeups. Ready
  queues, worker statistics, pause state, and per-worker actor-ID sequences
  occupy separate cache lines so workers no longer contend on frequently
  updated shared state. Actor IDs remain unique but are no longer allocated
  from one global sequence. Fewer clock reads and direct hardware timer reads
  on supported aarch64 and x86_64 CPUs further reduce the cost of short actor
  work and improve sub-microsecond runtime timing statistics on macOS. Other
  CPUs retain the monotonic clock fallback, and `--rts-verbose` reports the
  worker clock in use. [#3205] [#3206] [#3208] [#3210] [#3214] [#3215]
  [#3218] [#3219] [#3221]
- Read and write ready-queue heads and counts atomically, including where
  workers check a queue without taking its lock, removing data races that
  ThreadSanitizer reports at no added cost on x86_64 or aarch64. A queue's
  count is lowered only when a worker takes an actor, so it no longer drifts
  below the number of queued actors when workers race for the same actor.
  [#3232] [#3233]
- Run timed messages on monotonic clocks, so wrong or adjusted wall clocks no
  longer move pending delays. Linux and macOS use suspend-aware clocks and
  kernel timers instead of spinning through the last fraction of each delay,
  cutting CPU use by more than 90% in dense timer workloads. This trades
  busy-wait precision for normal OS wakeup precision, particularly on macOS;
  other platforms use libuv's monotonic clock and timer. [#3222] [#3231]
- Flush messages produced by a turn before an actor begins waiting for an
  awaited result, preventing another worker from resuming the actor
  concurrently and causing crashes, reordered messages, or incorrect timer
  baselines. [#3209]
- Use 64-bit lengths for `str`, `bytes`, and `bytearray`, allowing their core
  operations to produce values larger than 2 GiB. Large widths, counts, and
  totals are checked without integer overflow; values beyond the supported
  limit raise `ValueError`, failed allocations raise `MemoryError`, and
  bytearrays can grow beyond 1 GiB without looping. `bytes()` also rejects
  integers outside 0 through 255 before narrowing them. [#3191] [#3193]
- Fix correctness and crash bugs in `str` and shared sequence operations,
  including Unicode-aware tab expansion, empty-substring counting and
  replacement, separator splitting, negative search and slice bounds,
  negative replacement counts, quote escaping, large case conversions and
  slices, and negative-step list slice deletion. Numeric constructors now
  consume the whole input and consistently raise `ValueError` for invalid
  arguments, while `chr()` rejects surrogate code points. [#3185] [#3186]
- Make concurrent `xml.decode()` calls safe when parsing malformed documents
  and reduce parser pressure on the GC by keeping libxml2 allocations outside
  the GC heap, using per-parse error state, and parsing input in place. Each
  failed call now reports its own error and position instead of risking a
  double-free crash; the bundled libxml2 is updated to 2.15.4. [#3170] [#3175]
- Fix correctness and crash bugs across `bytes` and `bytearray`: ASCII-only
  case conversion and classification, representation quoting, tab expansion,
  suffix bounds, NUL-aware comparisons, separator splitting, partition
  results, stepped slice deletion, membership, and mutation range checks.
  Separator splitting no longer crashes with `maxsplit=0` or repeatedly copies
  the remaining input, and derived bytearrays no longer alias their inputs.
  `bytearray.hex()` now returns exactly two characters per byte, and environment
  byte APIs reject embedded NULs instead of truncating names or values. [#3171]
  [#3173] [#3174]
- Reuse fixed exceptions and their messages across builtin and standard-library
  failures, and reuse immutable builtin strings for `None`, `True`, `False`,
  and exact `str` values. Fixed-error benchmarks allocate 15-19% fewer bytes
  and run 5-7% faster while preserving exception types and diagnostics. [#3182]
  [#3183] [#3184]
- Add explicit C extension APIs for shared versus copied `str` and `bytes`
  storage, including length-taking variants that preserve embedded NULs and
  validate UTF-8. Existing conversion names retain their behavior during the
  migration. [#3179]
- Enable mprotect dirty-page tracking for incremental and generational GC on
  arm64 macOS by building the bundled collector with its maintained build
  configuration. Runtime input buffers now stay outside protected GC pages, so
  process, TCP, and UDP reads remain reliable when this mode is enabled;
  x86_64 macOS retains the previous fallback. [#3172]
- Hash values from their existing byte representation instead of allocating a
  `bytes` wrapper, and hash tuple components with one hasher while preserving
  component boundaries. `hash()` also bypasses the stateful hasher allocation
  for `int`, `u64`, `str`, and `bytes`. This removes per-value and
  per-component allocations, making short values about 25% faster,
  two-component tuples roughly 45-50% faster, and 64 KiB strings almost ten
  times faster to hash. [#3160] [#3161] [#3216]
- Add `acton.rts.get_gc_info()` for inspecting the collector's mode, configured
  and active dirty-tracking backends, marking and collection policy, heap and
  mark-stack layout, thread-local allocation behavior, and current heap, free,
  and unmapped byte counts. [#3146] [#3212]
- Add allocation-free `time.monotonic_ns()` for reading the monotonic clock as
  an integer nanosecond count in deadline checks and other hot loops. [#3217]
- Allocate `bigint` limb storage only when it is needed, and compute `%`
  without boxing a discarded quotient and `divmod()` tuple, reducing heap work
  for zero values and remainder-heavy arithmetic. [#3229]
- Add `math.ldexp(x, exp)` and `std.math.ldexp(x, exp)` for computing
  `x * 2**exp` across the full Acton `int` exponent range. [#3190]
- Update the bundled collector so unlimited generational collection can use
  parallel marking, idle `userfaultfd` monitoring sleeps, write protection
  handles Linux memory-mapping boundaries, and custom stop callbacks remain
  installed. Further fixes prevent missed `userfaultfd` writes, heap corruption
  in newly enabled thread-local and mark-stack modes, and allocation failure
  when a full heap can recover through collection. [#3144] [#3212]
- Include `bytes` and `complex` in `atom`, allowing APIs that accept immutable
  builtin values to receive them. Unsupported `atom` inputs to numeric
  constructors now raise `ValueError` instead of terminating the process.
  [#3156] [#3159]
- Return exactly two hexadecimal characters per input byte from `bytes.hex()`,
  preventing unrelated memory from being included in the result and corrupting
  hash strings. [#3133]
- Preserve embedded NUL characters in `str` and `bytes` literals, `%`
  formatting and interpolated strings, `print()`, regular-expression patterns
  and matches, and when decoding `bytes` or `bytearray` to `str`. Comparisons,
  hashing, iteration, prefix and suffix checks, and JSON keys and values use
  the complete string; decoding rejects invalid UTF-8 or trailing JSON input
  after a NUL instead of accepting a truncated prefix, and `json.decode()`
  rejects non-object roots. File operations reject paths containing a NUL with
  `ValueError` instead of operating on the prefix before it. Where libc is
  available, string comparisons use its optimized memory comparison rather
  than Zig's bytewise fallback. [#3125] [#3126] [#3128] [#3196] [#3199]
  [#3200]
- Allow list equality and inequality when elements implement only `Eq`,
  while ordering comparisons continue to require `Ord`. [#3120]
- Hash `bool`, narrow integers, and `float` by value, so equal values in
  separate objects work reliably as set elements and dictionary keys. Positive
  and negative floating zero now produce the same hash. [#3141]
- Add immutable `iset` values whose hashable elements make the set hashable as
  a whole, allowing them to be used as dictionary keys and nested inside other
  sets while mutable `set` values remain unhashable, and format them as
  `iset({...})` in `str()` and `repr()` output. [#3103] [#3109] [#3135]
- Return a valid empty string from `str.rstrip()` and `str.strip()` when they
  remove every character, including multibyte characters and custom strip
  sets. [#3138]
- Report `re.Match.start_pos` and `end_pos` and accept `re.match()`'s
  `start_pos` in character positions rather than UTF-8 byte offsets, keeping
  regular-expression indexes consistent with Acton string indexing for
  non-ASCII text. [#3165]
- Speed up `==` and `!=` for `str`, `bytes`, `bytearray`, `bigint`, `list`,
  `dict`, and tuple values by returning immediately when both operands refer to
  the same object instead of comparing their contents. This avoids unnecessary
  work for large values and containers, and means lists, dictionaries, and
  tuples compare equal to themselves even when they contain `NaN`. [#3106]
- Keep `range()` empty when its step points away from the stop value instead of
  yielding an erroneous element. [#3157]
- Fix `del` and `pop()` on small dictionaries, which hold at most two
  entries. Removing a key could corrupt the dictionary's entry count, so
  `str()` showed the dictionary as empty, serialization dropped its entries,
  and comparisons with the dictionary as the left operand checked only
  lengths, so `d == other` was true for any `other` of the same length.
  [#3236]
- Use libc's optimized memory fill where available, reducing time and CPU use
  in GC-heavy workloads while retaining Zig's implementation on platforms that
  need it. [#3139]
- Implement builtin helpers such as `enumerate`, `filter`, `map`, `max`, `min`,
  `sum`, and `zip` in Acton and streamline collection iteration to avoid
  allocation-heavy iterator handling in common builtin operations. [#3104]
  [#3131]
- Join `str`, `bytes`, and `bytearray` parts from `list` and `ilist` values
  without first materializing an identical temporary list, while preserving
  support for arbitrary iterables. [#3224]
- Drain queued writes before closing server-side TCP connections, preventing
  large response payloads from being truncated when
  `TCPListenConnection.close()` follows `write()`. [#3110]
- Use a stable min-heap for runtime timers, making large batches of `after`
  callbacks with increasing or equal deadlines scale logarithmically while
  preserving FIFO order for equal deadlines. [#3092]
- Write each chunk passed to `file.WriteFile.write()` at the current position
  instead of at offset 0, so later writes no longer overwrite earlier ones,
  and write all of the data when the system writes only part of it. [#3167]
- Add `append` to `file.WriteFile` to keep the content of a file and write at
  its end, and add `file.FS.rename()` to rename a file or directory. [#3167]

### Packages & Distribution
- Use Ubuntu 20.04 for Linux x86_64 CI and release artifacts to preserve glibc
  2.31 compatibility after Debian 11 package downloads stopped working.
  [#3089] [#3096]
- Fix bundled native dependency inputs for ActonDB and TLSuv by removing the
  backend dependency symlink, resolving backend packages through sibling
  dependencies, and matching TLSuv's active mbed TLS and keychain source set.
  [#3093] [#3094]

### Documentation
- Document division and remainder semantics for bounded signed and unsigned
  integers and `bigint`, including quotient rounding and remainder signs for
  negative operands. [#3114]

### Testing & CI
- Expand performance testing into a repeatable workflow for measuring
  individual benchmarks and how they scale with workload size. [#3105] [#3107]
  [#3112] [#3113] [#3115] [#3117] [#3118] [#3121] [#3124] [#3127]
  [#3130] [#3134] [#3139] [#3203] [#3204] [#3207] [#3220] [#3222]
  - `acton test perf` calibrates opt-in `t.loop()` benchmarks within a
    configurable time budget, warms up and measures fresh invocations, accepts
    explicit or recorded workload scales, and includes dedicated builtin and
    collection benchmarks.
  - `acton test perf --compare` accepts saved measurements or a Git revision;
    for example, `acton test perf --name my_test --compare git:main` compares
    a selected benchmark with `main`. Git comparisons build both versions,
    measure interleaved balanced pairs of fresh processes at a shared workload
    scale, and report uncertainty from the paired results while including
    uncommitted current-tree changes.
  - `utils/perf-compare` compares changes to Acton's compiler, runtime, or
    builtins against a Git revision using identical benchmark sources and a
    shared workload scale. It runs balanced process pairs, reuses cached
    baseline builds, supports selecting another benchmark project, and saves
    the source snapshot and measurements.
  - GC benchmarks measure collection under temporary allocations while
    retaining and updating an inventory of records, supporting comparisons of
    runtime and collector settings at explicit workload sizes.
  - Reports compare recorded baselines and show timing distributions, GC,
    allocation and memory statistics, peak RSS, and optional CPU, instruction,
    cycle, and IPC counters, with consistent elapsed-time measurement on macOS.
  - `acton test scale` varies `t.scale()` workloads across configurable start
    and end bounds, samples until growth stabilizes or resource limits stop the
    study, and supports three terminal charts for time, time per scale, and
    allocated bytes with readable binary units, plus journals and replay.
    Comparisons can use a recorded study or a Git revision, measuring the
    selected revision and the current working tree, including uncommitted
    changes, at the same completed workload sizes. Explicit end bounds apply to
    both revisions independently, and macOS scaling accounts for reclaimable
    memory before stopping.
  - Scaling charts default to zero-based linear axes, with `--log` available
    for wide ranges; compared curves share axes and show both final values.
  - Comparison summaries and legends list the baseline before the current run,
    color each label to match its curve, and keep wrapped headings aligned.
  - `acton test --rts-wthreads N` runs ordinary, performance, scaling, and
    stress test processes with a fixed worker count, includes it in cache and
    baseline identities, and enables reproducible scheduler scaling studies.
    The fleet benchmark measures a representative actor-and-timer workload,
    while the scheduling suite covers ring and independent-pair handoffs, deep
    mailboxes, fan-out, pipelines, latency under load, and work queued after
    replies. A timer-precision suite measures one-shot and periodic firing
    accuracy and CPU cost.
  - The cross-runtime `xlang` runner builds and interleaves equivalent Acton,
    Go, and Tokio scheduling workloads, then produces median summaries and
    interactive HTML charts for throughput, CPU cost, and latency.
  - Recorded performance and scaling baselines from different machines now
    still show deltas with an explicit warning instead of rejecting the
    comparison. Their live integration tests now run with the default
    `make test` suite and in CI.
- Stop running full baseline performance comparisons on every pull request;
  use `acton test perf --compare` or `utils/perf-compare` when a change needs
  targeted measurement. [#3145]
- Update standard-library tests to the supported testing signatures, restoring
  discovery and execution of tests that used the legacy callback form. [#3111]

### Compatibility Notes
- The buffers backing `bytes` and `bytearray` now contain exactly `nbytes`
  bytes, with no trailing NUL. C extensions must use the length, and code that
  needs a C string must reject embedded NULs and make a terminated copy.
  Serialized values remain compatible. [#3180]
- Generic code that only reads indexed, sliced, sequential, or mapping values
  should use `IIndexed`, `ISliceable`, `ISequence`, or `IMapping`. `str` and
  `bytes` implement `ISliceable`, `ilist` implements `ISequence`, and `idict`
  implements `IMapping` rather than the corresponding mutable protocols.
  [#3152]
- Custom iterators must return `just(value)` for each item and `nothing()` at
  exhaustion. Code that calls `next()` or `__next__()` directly must inspect
  the returned `maybe` value. [#3137]
- Require predicates passed to `filter()` to return `bool`; code that returned
  another truthy value must convert it explicitly. [#3131]

## [0.30.0] - 2026-09-03

### Language
- Complete soft-keyword parsing for declaration words such as `actor`,
  `class`, `extension`, `from`, `import`, `protocol`, and `type`, keeping them
  usable as names inside functions, classes, protocols, extensions, and actors
  while reporting imports after module definitions as a clear parse error.
  [#3038]

### Compiler & Build
- Preserve hidden protocol-witness fields when importing constrained generic
  classes, fixing subclass layout corruption and serialization round-trips for
  generic classes subclassed from another module. [#3037]
- Avoid duplicate visible protocol witnesses when importing and defining
  extensions, keeping witness lookup canonical when the same protocol/type
  pair is available through rival modules or ancestry paths. [#3061]
- Cache imported module closures and attribute-owner lookups during type
  checking, cutting repeated import and attribute scans so large generated
  modules with many attribute selections type-check in seconds again instead
  of minutes. [#3073]
- Resolve inherited protocol-witness slots during type checking instead of
  late C generation, making witness classes complete for diamond, generic,
  cyclic, and imported extensions while reporting conflicting inherited
  signatures as compiler errors. [#3049]
- Use ThinLTO for non-debug Linux release builds, preserving cross-module
  optimization while making final links faster and less memory intensive for
  large projects. [#3060]
- Keep scalar parameters boxed when overriding generic class methods, so calls
  through the generic method slot unbox values inside the callee correctly and
  parameter rebinding does not mutate the caller's box. [#3043]
- Compile list, set, and dict comprehensions used in `if`, `elif`, and `while`
  conditions without moving the generated comprehension helper out of scope.
  [#3041]
- Deduplicate protocol witnesses for parameterized extensions by comparing
  their schematic types, so generic classes with equivalent constraints do not
  lose needed witness lookups when type parameter names differ. [#3065]
- Commit refreshed cached module interfaces before later compiler phases read
  them, so incremental builds see a reliable front-end completion boundary and
  keep progress reporting balanced. [#3068]
- Compile postfix `!` on actor calls inside dict, list, and set comprehensions,
  preserving effects and type conversions so generated C uses the correct
  calling convention. [#3057]
- Compile forced unwrap and optional chaining through named and positional tuple
  selections, and report unsupported row-rest selectors normally instead of
  crashing the compiler. [#3055]
- Escape generated C identifiers that match C keywords using order-independent
  lookup, including underscore-prefixed keywords and C23 `typeof_unqual`, so
  generated code avoids reserved-word collisions. [#3044]
- Compile base, std, and generated project C with `-fwrapv`, making fixed-size
  signed integer arithmetic wrap consistently in debug and release builds,
  including overflowing left shifts. [#3050]

### Runtime & Standard Library
- Decode JSON integers into Acton `int` or `bigint` values without losing
  precision, including oversized signed and unsigned tokens, and encode
  `bigint` values as JSON numbers by default with a `bigint_as_string` option
  for string-based consumers. [#3047] [#3053]
- Add Acton Object Notation support through new `aon` modules, with
  source-aware parsing, deterministic encoding, nested sections, lists, named
  tuples, comments, and direct conversion through the same data representation
  as JSON. [#3077]
- Build tuples in one allocation by storing components inline with the tuple
  object, reducing construction memory use and keeping deserialized tuples in
  the same compact layout. [#3070]
- Handle set elements whose hashes use the high bit without hanging lookups,
  keeping membership, deletion, reinsertion, resizing, and serialized
  tombstones consistent across supported target widths. [#3075]
- Return both coalesced HTTP responses to pipelined `http.Client` callbacks,
  preserving the parser remainder so later responses stay matched to the
  correct outstanding request. [#3067]
- Fix `base64.encode()` and `base64.decode()` for empty byte strings, and make
  invalid base64 input raise `ValueError` instead of aborting the process.
  [#3066]
- Upgrade the bundled yyjson JSON library to 0.12.0. [#3052]

### Testing & CI
- Add core-language regression tests for `await` values, exceptions, chaining,
  fan-in, fan-out, queued messages, timers, and mixed outcomes, pinning the
  observable semantics before runtime future/message handling is reworked.
  [#3034]
- Stabilize the project-lock regression test by waiting for the child compiler
  to report that it is blocked on the lock before releasing it. [#3069]

## [0.29.1] - 2026-07-22

### Language
- Add `type` aliases for naming existing types, including parameterized
  aliases such as `type Dict[K(Hashable)] = dict[K, str]`, so annotations,
  casts, imports, witness resolution, generated docs, and completion can use
  alias names while the compiler expands them for checking. [#3026]
- Treat top-level statement initiators such as `actor`, `class`, `extension`,
  `from`, `import`, `protocol`, and `type` as soft keywords, so they can be
  used as parameter or local names when they are not starting a declaration or
  import. [#3027]

### Compiler & Build
- Commit cached module-interface rows synchronously before reporting a module's
  front pass as complete, making `.tydb` writes part of front-pass completion
  and reporting write failures as normal compiler diagnostics. [#3019]
- Compile pure lambdas that return tuples without crashing eta reduction when
  the lambda parameter itself is not tuple-typed. [#3024]

### CLI & Project Workflow
- Show local project signatures without the project-prefix in `acton sig`
  output, including imports and nested type and witness references. [#3030]

### Runtime & Standard Library
- Fix `str.splitlines()` linebreak detection so newline and CRLF-separated
  strings split into the expected lines. [#3023]
- Register failed continuations for serialization and reject unregistered
  classes during serialization, preventing silent DB recovery corruption when
  exceptions propagate to waiting actors. [#3031]

## [0.29.0] - 2026-07-10

This release drastically improves compile times for modules that import very
large modules. The compiler tracks what specific names are used from each
import and selectively loads exactly those names, avoiding reading full
imported modules.

### Language
- Derive `Eq`, `Ord` and `Hashable` for tuples whose components implement
  them: tuples now support `==`, the comparison operators and `sorted()`, and
  work as dictionary and set keys. Equality and ordering are componentwise at
  a single common type, so comparing tuples of different shapes (positional
  vs named, or reordered field names) is a type error. Witness classes are
  registered for serialization with preassigned class ids, shifting all
  dynamically assigned class ids once. [#3009]
- Add a compiler-synthesized `__get_attr__(name: str) -> ?value` reflection
  getter on every class, returning boxed instance attributes by their Acton
  names while reserving `__get_attr__` against user definitions. This lets
  serializers reflect over attributes without forcing every attribute subtree
  to stay reachable in large generated data models. [#2993]
- Compute bytes literal lengths correctly when a hex escape is immediately
  followed by another hex digit, matching the generated split C string
  fragments instead of letting the escape consume too much of the following
  text. [#2996]
- Use tuple truth values safely in `if`, `while`, `not`, and conditional
  expressions, fixing a panic when tuple `__bool__` returned an unboxed C
  `bool`. [#3004]

### Compiler & Build
- Track what specific names are used from each import and selectively load
  exactly those names, avoiding full imported-module reads during type
  checking, back passes, final C compilation, and cached implementation-hash
  refreshes. Deferred back passes are enabled for normal modules, and tested
  large-module cases see 10,000x improvements. [#2930] [#3000] [#3005]
  [#3008]
- Speed up large generated modules by deduplicating external witnesses within
  each protocol/type bucket instead of scanning every accumulated witness.
  [#2999]
- Generate direct C calls for statically known builtin protocol methods on
  builtin types, avoiding witness-table dispatch for those calls while keeping
  the existing builtin witness values available to the generated code. [#2935]
- Continue primitive unboxing with `bool`, one of the most common value types
  in Acton programs, representing it as an unboxed C `bool` through generated
  code and builtin/runtime method tables while preserving inherited method
  calls that return `bool`. [#2976]
- Preserve loop-carried locals assigned inside `for` loops in optimized release
  builds, fixing cases such as explicitly provided `argparse` sub-command
  options being lost under `--release=fast`. [#2981]
- Enable link-time optimization for non-debug Linux builds, including generated
  projects, base, std, backend, and bundled runtime dependencies, while keeping
  Debug builds fast. [#2982]
- Compile local bindings that shadow functions, including assignments inside
  branches, without letting the global function name suppress the generated C
  local variable declaration. [#2988]
- Preserve boxed values for primitives stored across awaited actor calls, so
  augmented assignments update `int` and `float` locals safely after an
  `await` instead of corrupting the boxed cell slot. [#2998]
- Compile continuation calls that return proc values through closure
  conversion, fixing `### BAD contArg` crashes in `actonc --llift` and other
  passes that force the generated continuation type annotations. [#3014]
- Initialize module globals in bounded chunks and assign simple top-level
  globals directly, avoiding startup stack overflows and oversized temporary
  frames in modules with many generated globals. [#3015]
- Raise the compiler process open-file limit on startup, reducing
  file-descriptor failures during large concurrent builds and cache-heavy
  projects. [#3002]
- Avoid macOS cached-interface lock exhaustion after interrupted builds by
  building vendored LMDB with process-shared mutexes instead of global named
  semaphores. [#3007]

### CLI & Project Workflow
- Prevent parallel `acton test` runs from hanging when a worker or output
  reader fails, reporting the runner failure or captured output error instead
  of waiting forever for a missing completion event. [#2972]

### Runtime & Standard Library
- Add UDP support to `net`, with `UDPCap`, fixed-remote `UDPConnection`
  sockets, bound `UDPListener` sockets, peer address and port reporting, and
  listener replies to arbitrary peers. [#2989]
- Add `serialize(obj) -> bytes` and `deserialize(data) -> value` builtins for
  in-memory object graph round-trips, preserving shared and cyclic references
  and rejecting actors that cannot be serialized without a global reference
  map. [#2997]
- Report missing or empty `process.Process` and `process.RunProcess` commands
  through `on_error`, and mark failed spawns as not running so follow-up
  process operations are safely ignored. [#2986]
- Serialize `bigint` values with their own class id so multi-word integers
  round-trip through Acton serialization instead of being decoded as normal
  `int` rows. [#2994]
- Serialize `bytes` values with their own class id so they round-trip as
  `bytes` instead of deserializing as `str`. [#2995]
- Preserve shared object references during deserialization by using the same
  integer key representation for back-reference registration and lookup,
  fixing repeated references that previously decoded as missing values. [#3011]
- Fix `json.Json` actor actions so `decode`, `decode_list`, `encode`, and
  `encode_list` call the shared JSON implementations instead of recursively
  calling themselves. [#3017]

### Packages & Distribution
- Speed up macOS CI by reducing the PR test matrix to faster macOS 26 runners,
  while release artifacts still target macOS 15 for both the Zig target and
  Haskell binary deployment floor and publication stays gated on macOS 15 smoke
  tests. [#2992]
- Speed up package CI by building Debian and RPM packages from the same
  prebuilt `dist/` tree, avoiding the slow, hard-to-cache Debian package
  rebuild while sharing installed-payload validation and package version checks
  across both package formats. [#2987]
- Expand ecosystem CI coverage with standalone `acton-ssh` and `acton-grpc`
  test jobs, and drop the stale standalone `ncurl` job now that its source
  lives in StratoWeave. [#2974]
- Compress RPM payloads with zstd, and check for the `zstd` tool before
  building RPM packages. [#3001]

### Documentation
- Document the type checker's witness environment invariants, active and closed
  witness lifetimes, enumeration order, and possible exact-lookup split in the
  compiler developer guide. [#2978]

## [0.28.3] - 2026-06-23

This release is another proxy workaround release. Acton now keeps one more
dependency path away from Zig's own fetcher because Zig still cannot reliably
fetch HTTPS archives through an HTTP CONNECT proxy.

### Packages & Distribution
- Pre-seed Zig's package cache for transitive `.url` dependencies declared by
  path-based Zig packages in `build.zig.zon`, using Acton's proxy-aware HTTP
  downloader instead of letting Zig fetch those archives during final
  compilation. [#2970]
  - This covers Acton package dependencies such as `acton-zlib` that carry a
    local Zig package whose own manifest pulls a source archive like
    `zlib_upstream`; previously `acton fetch` could succeed through the proxy
    and then `acton build` still failed later when Zig tried to resolve the
    nested archive itself.
  - The workaround is intentionally boring: parse enough ZON to find dependency
    `url`, `hash`, `path`, and `lazy` fields, follow local path deps, seed
    non-lazy remote archives into the same Zig cache, and avoid cycles or
    duplicate downloads.
  - We only need this because Zig's CONNECT proxy support is still broken for
    this path: it sends an absolute-form request URI inside the tunnel and the
    origin closes the connection, typically surfacing as `invalid HTTP response:
    HttpConnectionClosing`.
  - The proxy regression harness now builds a project that depends on a real
    Acton package with a transitive Zig dependency, so proxy-only networks cover
    the frustrating "fetch succeeded, final compile failed anyway" case.

## [0.28.2] - 2026-06-22

Package and dependency operations now consistently use HTTP CONNECT proxies.
Linux release artifacts also target glibc 2.28 for older distro compatibility.

### Compiler & Build
- Avoid arm64 parser crashes in concurrent builds by compiling `Acton.Parser`
  without GHC full-laziness floating, keeping parser closures local to each
  parse while preserving parser and compiler concurrency. [#2964]

### Packages & Distribution
- Use a common proxy-aware HTTP path for dependency downloads, package
  metadata, package index updates, and archive rehashing, so `acton install`,
  `acton pkg add`, `acton pkg upgrade`, and `acton zig pkg add` work behind
  HTTP CONNECT proxies. [#2963]
  - Earlier proxy fixes were spot solutions and not universal.
  - Network failures use the same proxy diagnostic instead of leaking raw
    `http-client` request records, and connection-level proxy failures fail
    fast while server-side rate-limit and transient errors still retry.
  - The proxy regression harness covers package index updates and package
    upgrades in addition to dependency archive downloads.
- Target glibc 2.28 for Linux release builds on both x86_64 and aarch64,
  using the Makefile's pinned Zig glibc target instead of deriving it from the
  builder container. [#2959]
  - Compiler-linked static dependencies such as zlib, GMP, and tinfo must come
    from Acton's `bdeps/out` tree, so missing build-time archives fail clearly
    instead of falling back to host libraries built for a newer libc.

## [0.28.1] - 2026-06-20

### Compiler & Build
- Report the final Zig build step duration from the live progress task shown
  during `acton build`, keeping the final build log consistent with the visible
  CLI progress timer and avoiding a misleading completion line when the final
  build fails. [#2939]
- Read bundled base and std `.tydb` interface databases as immutable system
  inputs, so installed distributions and `--syspath` roots can reuse read-only
  interfaces without LMDB lock files while project and dependency caches keep
  normal locking. [#2945]
  - Distribution builds remove generated LMDB lock files from packaged base/std
    caches and normalize `data.mdb` permissions so release tarballs ship
    world-readable interface databases.
- Box unboxed numeric values before they flow through `value` use sites,
  fixing assignments, conditionals, `isinstance`, and `and`/`or` expressions
  after primitive unboxing. [#2943]

### CLI & Project Workflow
- Use local module names without redundant project prefixes in imports,
  signature inspection, build and test output, diagnostics, snapshot
  directories, and stale-output pruning while keeping project-qualified
  identities for internal caches and dependency layout. [#2937, #2941, #2946,
  #2949]
  - Dependency `lib` modules can be imported and inspected with the dependency
    package name, for example `import dep_a` and `acton sig dep_a`, instead of
    spelling the generated `dep_a.lib` module.

### Packages & Distribution
- Publish signed RPM package repositories at `rpm.acton.now` and
  `rpmtip.acton.now`, with signed package and repository metadata for DNF/YUM
  clients and install docs for stable and tip repositories. [#2957]
- Restore `http_proxy` and `https_proxy` handling when x86_64 Linux release
  builds fetch package dependencies, fixing a proxy-only-network regression from
  the 0.28 build and linking changes where Acton connected directly even though
  earlier Acton releases used the proxy. [#2956]
  - Dependency download failures report the proxy variable and proxy
    environment Acton used, with a hint for checking proxy configuration.
  - A `make test-proxy` Docker harness and CI job validate release artifacts on
    amd64 and arm64 hosts behind a proxy-only network.
- Add RPM packaging via `make rpms`, producing packages from an existing
  `dist/` tree and validating them in Fedora CI by building, installing, and
  compile-testing the generated RPMs. [#2948]
- Prune upstream tests, scripts, maintenance files, and docs when extracting
  distribution dependencies, keeping release artifacts focused on runtime
  files. [#2948]
- Declare `ca-certificates` as a Debian package dependency and install it in the
  container image, so package downloads over TLS work on stripped-down systems
  without relying on another package to provide system CA roots. [#2952]
- Force Acton's macOS Zig SDK fallback for spawned Zig builds even when
  `DEVELOPER_DIR` is already set, fixing Homebrew source builds with macOS 26
  Command Line Tools. [#2938]
  - The Homebrew formula installs `lsp-server-acton` explicitly and avoids
    copying `dist/bin` into the formula prefix.

### Documentation
- Index `CHANGELOG.md` into Ask Acton separately from the guide docs, so release
  notes are available in chat search and changelog updates refresh that source
  independently. [#2944]

## [0.28.0] - 2026-06-16

By a wide margin, the fastest Acton to date! Massive compilation speedups,
mostly from optimized data structures (HashMaps, IntSets etc) rather than
linear list searches, concurrent type checking and concurrent parsing etc -
which makes the compiler over 5000x for a particularly large test module
(~300MB .act file). A new back pass compilation technique, which we call
Deferred Back Passes (DBP), selects only the interesting parts of a module for
compilation, providing another massive speedup.

### Compiler & Build
- Add concurrent top-level type checking for total statements, allowing the
  compiler to check independent top-level definitions in parallel while keeping
  source-order semantics for non-total statements. [#2773, #2782]
  - Verbose and timing builds now report inferred signatures for non-total
    statements, making it easier to add explicit signatures and unlock more
    concurrent checking.
  - Type errors from independent total statements are collected into multiple
    diagnostics instead of stopping at the first failing statement.
  - Use a fixed worker pool with bounded lookahead, improving memory behavior
    and performance for modules with many independent top-level definitions.
- Parse modules in parallel by splitting top-level statement chunks across
  parser workers, reducing parser latency for large source files while
  preserving source-order results. [#2787]
  - `--parse-serial` keeps the whole-file parser available for debugging and
    fallback comparisons.
  - Module-suite validation now uses a set-based duplicate check, avoiding
    quadratic validation time in large projects.
- Report parser progress percentages during builds, giving useful feedback for
  very large files before type checking starts. [#2784]
- Report hashing as its own front-pass progress phase in CLI and LSP builds, so
  large modules show source, implementation, interface, and dependency hashing
  work instead of appearing stuck after type checking. [#2905]
  - Type-checking and hashing progress updates are paced to keep detailed
    progress reporting from slowing large-module builds through excessive UI
    churn.
- Report active back-pass progress for normalize, deactorize, CPS, lambda
  lifting, boxing, code generation, render, and write steps, so CLI and LSP
  builds show which generated-code phase is currently running. [#2808, #2853]
- Generate unboxed code for bounded integer and float values through the boxing
  and code-generation passes, a major reduction in wrapper allocation and
  box/unbox traffic for numeric Acton programs. Fewer boxes also means less
  memory traffic and less garbage for the runtime to collect, so numeric-heavy
  code can improve both by doing faster primitive work and by putting less
  pressure on the memory subsystem and garbage collector. [#2824, #2890]
  - Builtin, base, and standard-library C implementations now use raw C values
    for unboxed integer and float operations where the Acton type is known.
  - Cached module interfaces from older boxed-primitive compiler versions are
    treated as stale and rebuilt instead of being reused across the
    representation change.
  - As one example, the existing `examples/sumto.act` benchmark at 30 million
    integer additions dropped from about 960 MB of GC heap allocation to about
    54 KB, with reported GC time falling from about 2.05 seconds to 0 ms and
    wall time from about 1.47 seconds to about 0.12 seconds.
  - In a standalone run of the DCT performance fixture at size 2,000, GC heap
    allocation dropped from about 768 MB to about 384 MB, reported GC time from
    about 1.58 seconds to about 0.79 seconds, and wall time from about 1.14
    seconds to about 0.65 seconds.
- Preserve each module's import context in cached module interfaces, so builds,
  `acton sig`, documentation, and completion can reuse cached interfaces without
  losing imported class and protocol information. [#2779]
- Store cached module interfaces in LMDB-backed `.tydb` directories instead of
  monolithic `.ty` files, keeping corrupt or version-mismatched entries as safe
  cache misses while adding keyed records for headers, imports, names, hashes,
  dependency hashes, and typed statements. [#2819, #2855, #2858, #2889, #2896,
  #2907]
  - Full reads reconstruct source-order environments from explicit order keys,
    and cache copy and cleanup paths now handle directory artifacts.
  - Cache values are encoded with `persist`, improving `.tydb` write and read
    time for large generated interfaces while treating older binary-encoded
    caches as stale rebuilds.
  - Dependency hashes are indexed by provider module and name, so stale-cache
    checks can skip unchanged modules cheaply and only inspect the dependency
    names a cached module actually used when an upstream module changed.
  - Preparing `.tydb` entries for names, hashes, extensions, and typed
    statements now happens in strict concurrent chunks before the LMDB write
    transaction, and CLI progress distinguishes preparation from writing.
  - Read transactions retry transient LMDB lock-table setup errors with a fresh
    environment and a longer backoff window, matching the existing retry path
    for environment opens.
  - Build and statically link LMDB from a pinned bundled dependency so compiler
    builds do not depend on the host LMDB installation.
- Run front-output writes asynchronously after front passes, so cached
  interface writes, `.tydb` copies, and documentation rendering can overlap with
  downstream work while watch and LSP builds discard stale-generation writes.
  [#2851]
- Add deferred back passes for very large modules, letting the compiler run the
  normal front passes first and then generate code only for declarations that
  are reachable from the program, similar to tree shaking, dead-code
  elimination, or link-time optimization for generated Acton modules. [#2843,
  #2884]
  - Automatic selection starts at modules with at least 1,000 top-level names;
    `--dbp MOD[:NAME,...]` can force focused experiments, and `--no-dbp`
    disables both heuristic and forced selection.
  - Deferred back passes prune typed modules to interested names, root actors,
    local dependency closures, and class/protocol extension dependencies before
    running the existing back-pass chain.
  - Modules at explicit `Build.act` library boundaries compile normally so
    declared library outputs keep their full generated surface.
- Skip build-time HTML documentation pages for modules with more than 10,000
  top-level names while keeping compilation and cached interfaces intact. The
  generated project documentation index still lists those modules without
  linking to missing pages, and explicit `acton doc FILE.act` requests still
  render the requested source file. [#2884]
- Fix concurrent `.tydb` reads so shared interface caches retry transient LMDB
  lock-file setup races and propagate environmental errors with their real
  cause instead of reporting a missing interface. [#2841]
- Speed up compiler environment lookups, scans, module-environment rewrites,
  attribute queries, solver candidate enumeration, substitutions, and witness
  resolution in large modules by indexing active names, signature and
  definition locations, state-variable and type-variable names, solver
  candidate sets, term substitutions, and type witnesses; separating closed
  imports and finalized top-level names from live local bindings; avoiding
  temporary inherited-attribute lists for single-attribute queries; reading
  substitution state once per traversal; narrowing used-substitution tracking to
  active entries; and deduplicating reserved names with a hash index while
  preserving source-order semantics. [#2789, #2796, #2797, #2799, #2800, #2816,
  #2833, #2837, #2839, #2840, #2924]
- Speed up documentation rendering and generated-name hashing by indexing
  documentation type lookups and hashing internal/generated names without
  rendering prefix strings. [#2830, #2831]
- Report more detailed front-pass timing for type reconstruction, result
  forcing, hash computation, cached interface writes, and documentation output,
  and speed up signature validation by checking bindings through a set. [#2848]
  - Build progress output now keeps long five-digit second durations aligned
    with shorter timings, using the same width for active progress lines and
    completed timing logs. [#2901, #2908]
  - Multi-line type-check result blocks, including timing details and inferred
    signatures, are emitted atomically so concurrent module builds cannot
    interleave another module's progress between detail lines. [#2925]
  - Build progress labels avoid repeating the project prefix when module names
    are already project-qualified, keeping dependency build output shorter and
    easier to scan. [#2929]
- Speed up back-end work on large modules by indexing code-generation name
  membership and boxed variable lookups, and by tracking boxing-pass witness
  names with a hash set, reducing repeated scans during boxing and generated
  C/H rendering. [#2806, #2810, #2895]
- Hash implementation fragments and normalized source/implementation AST
  fragments through direct byte and structural streams, making cached change
  detection cheaper while preserving per-name build hashes and ignoring
  location-only source changes. [#2811, #2897, #2900]
- Hash per-name source/implementation and interface fragments in parallel, and
  deduplicate dependency lists before unaliasing or writing `.tydb`
  dependency-user rows, speeding the hash phase and large generated interface
  writes while preserving stable cache contents. [#2921]
- Fix quantified type-variable scope cleanup so leaving an inner quantifier only
  drops witnesses associated with the removed variables, preserving unrelated
  witnesses for later type checking. [#2802]
- Fix actor state-variable inference so unannotated `var` fields keep their
  inferred type when actor assumptions are matched instead of being widened to
  `value` after ordinary assignments. [#2894]
- Fix generated C declarations so parameters, return values, and local
  declarations all keep `volatile` when the compiler environment marks the
  variable as volatile. [#2898]
- Fix generated protocol witness method tables so inherited abstract slots are
  filled through forwarding wrappers only from concrete ancestor witness
  classes, avoiding both empty slots across multiple protocol inheritance paths
  and unrelated classes that merely share a method name and ABI. [#2887,
  #2927]
- Bump the GHC toolchain to 9.8.4 (Stackage lts-23.28), fixing a rare arm64
  segfault in the compiler. GHC 9.6.6's runtime could crash in the garbage
  collector by following a NULL closure pointer (GHC #24791, black holes in
  large objects); the static LMDB interface cache shifted the binary layout
  enough to expose it, producing intermittent SIGSEGVs on arm64 (Linux and
  macOS) during `pkg` operations and when compiling some programs. 9.6.7
  reduced the crash rate and 9.8.4 eliminates it (0 crashes across thousands of
  builds that reproduced it on 9.6.x). [#2832, #2834]

### CLI & Project Workflow
- Resolve project modules under their `Build.act` project name, so dependency
  modules are imported through the name declared in the `dependencies` table.
  For example, a dependency listed as `"analytics": (...)` is imported with
  `import analytics.events`, while local project modules still support
  unprefixed imports. [#2914]
  - Importing a dependency name resolves to that dependency's `lib.act`, so
    `import analytics` works for the dependency root module and
    `import analytics.events` works for other dependency modules.
  - `acton sig`, root actor selection, `--modules`, deferred-back-pass module
    selectors, library outputs, generated file paths, and incremental rebuild
    traces understand project-qualified module names.
  - Projects now reject source trees whose first module path segment overlaps a
    declared dependency name, avoiding ambiguous imports between local source
    modules and dependency projects.
- Add `acton repl`, a live interactive Acton shell for trying code, inspecting
  values, and getting immediate feedback as you explore. [#2842]
  - It uses the normal compiler pipeline inside a scratch REPL directory, so
    inputs are parsed, type checked, code generated, and run like ordinary
    Acton code; session and evaluation modules are compiled as dynamic
    libraries so most evaluations avoid the long runner relink step.
  - Because each interaction produces and reruns a normal executable, the REPL
    does not keep a live interpreted runtime. Retained imports, declarations,
    and setup assignments are replayed for each evaluation, unlike REPLs that
    keep an interpreted process alive between inputs.
  - The REPL retains imports, declarations, and setup assignments as session
    source, prints non-`None` expression results, supports multi-line blocks,
    and provides `:show`, `:reset`, `:dep`, and `:quit` commands.
- It is now possible to customize project library output in `Build.act` by
  declaring selected modules as named static or dynamic libraries that
  executables can link against. [#2809]
  - Dynamic libraries are installed in the normal output layout with executable
    rpaths, so a project can rebuild a library module and keep running an
    existing executable against the updated shared library.
  - Incremental builds keep every module in a declared library together, so
    library artifacts stay complete even when only one member module changed.
- Use the canonical `acton` binary in Makefile build, test, distribution, and
  release recipes while keeping `actonc` as a compatibility symlink and install
  alias. [#2882]
- Let `Build.act` Zig dependency options refer to the compiler toolchain's
  bundled dependency directory with the `{sysdeps}` sentinel, written as
  `"{{sysdeps}}"` in Acton strings, so project wrappers can use bundled headers
  and libraries without hardcoding the installed `dist` path. [#2915, #2917]
  - Commands that rewrite `Build.act`, such as `acton pkg add`, now re-escape
    literal braces in strings so sentinel values and other brace-containing
    names, descriptions, dependency keys, and option values round-trip safely.
  - Unescaped interpolation in Zig dependency option values now reports a clear
    project error naming the dependency and option instead of silently dropping
    the option from the generated Zig build.

### Runtime & Standard Library
- Add an RTS sync-pause primitive for worker threads, allowing a worker to
  cooperatively park the rest of the worker pool around synchronized runtime
  operations such as dynamic library code reload. [#2815]
- Expose standard library modules through a bundled `std` project and namespace,
  so applications can import modules such as `std.json`, `std.argparse`, and
  `std.xml` without declaring an external dependency. [#2817]
  - Project builds add an implicit `std` dependency unless one is declared, and
    compiler lookups include bundled `std` interfaces alongside base.
  - The distribution builds and ships `dist/std` separately from `dist/base`,
    keeping base focused on builtins and runtime support.
- Fix XML decoding so comments between text/CDATA nodes and child elements are
  ignored while preserving the surrounding text and tail content. [#2886]
- Fix macOS crash handling so the RTS can print a backtrace without relying on
  Linux `/proc/self/exe`, then restore the platform crash handler before
  re-raising the original signal. [#2909]
- Move TLS and DNS native I/O allocations to explicit ownership, keeping
  mbedtls and tlsuv state off the GC heap while preserving GC roots for libuv
  handles. TLS listeners and connections now close native streams through
  explicit close paths with actor cleanup as a safety net, queued TLS writes
  keep their payloads alive until completion, and immediate TLS connect setup
  errors are reported to callbacks instead of being ignored. [#2911]
  - `TLSListener` now exposes `close()`, accepted TLS connections can outlive
    the listener actor, and accepted connections stay pinned to the worker
    thread that owns their libuv stream.
- Fix `list.index` on empty lists so it raises `KeyError` for a missing element
  instead of rejecting the default stop position. [#2801]

### Packages & Distribution
- Change x86_64 Linux builds from statically linked GNU libc to dynamically
  linked GNU libc while keeping other libraries statically linked. [#2774,
  #2781]
  - The x86_64 Linux release job and Debian package builds run on Debian 11 to
    provide a glibc 2.31 floor.
  - Nightly CI still covers Debian 11, 12, and 13 on x86_64.
  - CI now validates the dynamic library set and maximum required GLIBC version
    for `acton`, `lsp-server-acton`, and `actondb`.
- Build the compiler's host-linked C libraries with bundled Zig projects
  instead of host static archives, so release builds can link `zlib`, `gmp`, and
  `tinfo`, and LMDB against the selected platform target. [#2819, #2822,
  #2827]
  - Linux compiler links prefer the bundled static archives and Zig's libc++ /
    libunwind over host libraries, preserving the chosen glibc target.
  - macOS compiler links can use the same bundled static archive path for zlib,
    with Mach-O archive alignment and a stable macOS deployment target.
- Vendor the `diagnose` compiler diagnostic library from upstream after
  `diagnose` removed its stale `text <=2.0` dependency, so compiler builds can
  use the resolver's `text` package instead of pinning `text-2.0` just for
  diagnostics. [#2783]
- Keep Acton-owned Zig build files for bundled dependencies in this repository
  and overlay them during dependency extraction, making Zig build glue easier to
  update while allowing dependencies without source changes to use upstream
  source archives. [#2805]
- Port Acton and bundled dependency build files to Zig 0.16, including remote
  dependency fetching and cache archive extraction for `acton pkg add`,
  `acton fetch`, and project builds with remote dependencies. [#2807]
- Fix release tarball naming to use the stamped `VERSION_INFO` directly, so
  `make release` keeps the tarball version aligned with the compiler version
  and tagged releases keep plain version numbers. [#2928]
- Fix Windows Acton program execution by building the vendored libuv Windows C
  sources without Zig/Clang's null sanitizer, avoiding a sanitizer trap in
  libuv's async wakeup path. [#2902]

### Documentation
- Document when and how to use the Acton container image, including
  copy-pastable Docker commands for checking the compiler version and building
  the current project. [#2767]
- Document dependency import prefixes across the user and developer guides,
  including `Build.act` dependency-name examples, dependency `src/lib.act`
  imports through the dependency name, and other dependency modules under the
  same prefix. [#2932]

### Testing & CI
- Add make targets for accepting compiler golden outputs, including separate
  targets for Sydtest goldens, Acton Tasty goldens, and the combined compiler
  golden workflow documented in the developer guide. [#2821]
- Assert incremental rebuild behavior directly in compiler tests, checking
  stale and fresh modules, type checking, code generation, public-hash
  propagation, doc-only edits, and codegen-only stale outputs instead of
  comparing fragile concurrent progress-output goldens. [#2923, #2926]
- Add dedicated compiler benchmark drivers for performance work. [#2794, #2813]
  - The type-checking benchmark reports parse, environment, kind-checking, and
    type-checking timings, with optional RTS allocation and GC statistics.
  - The compiler pipeline benchmark can stop after parsing, kind checking, type
    checking, front passes, documentation-aware front passes, or the full
    front/back pipeline.
- Refresh Acton compile-cache snapshots from nightly and manual workflow runs,
  while pull request and push builds restore those snapshots without saving new
  cache entries. [#2823, #2826]
  - Haskell dependency caches are keyed separately from the Acton/Zig compile
    cache, and cache saves require successful build and release steps so failed
    builds cannot publish partial snapshots.
  - The Acton/Zig compile cache uses one stable per-platform key refreshed by
    producer runs, with stale entries evicted before saving so CI does not keep
    a week of duplicate snapshots.
  - The nightly producer workflow now runs at 02:00 UTC. [#2931]
- Run cross-compilation checks in a dedicated CI job after Debian packages are
  built, covering macOS, Windows, GNU/Linux, and musl targets without bloating
  the default test job's compile cache. [#2850, #2852, #2902]
  - Windows cross-compilation uses `--no-threads`, matching the supported
    Windows target mode, and nightly/manual runs refresh a separate
    cross-compilation cache.
  - Cross-compiled Windows `hello.exe` artifacts are preserved and run on
    matching x86_64 and arm64 Windows runners.
  - Linux container jobs free host disk before restoring compile caches, and
    release, container, apt, and Homebrew publishing jobs now wait for the
    cross-compilation job.
  - The cross-compile job installs the freshly built Debian package with
    `dpkg -i`, avoiding unrelated hosted-runner apt repository failures while
    still testing the produced artifact. [#2904]
- Keep CI cache restores clean after Stack/GHC changes by removing broad Stack
  restore-key fallbacks, and make the standard-library time test tolerate slow
  CI startup while still catching gross clock errors. [#2836, #2838]
- Cache downloaded source archives in source-build and Debian package-build CI
  jobs with keys based on dependency build inputs, so transient archive download
  failures are less likely to break unchanged release builds. [#2856]
- Retry network-bound package-manager installs and flaky distributed-database
  test binaries in CI, and print Linux container disk usage around cache restore
  and test execution to make out-of-space failures easier to diagnose. [#2846]
- Run REPL command tests against the normal persistent scratch path and add
  in-process renderer checks, while keeping explicit `--tempdir` coverage for
  scratch-directory isolation behavior. [#2881]
- Avoid running the compiler standard-library test groups twice in `make test`
  by leaving those checks to `test-stdlib`. [#2870]
- Switch external application CI coverage from the old Orchestron repository to
  StratoWeave while keeping the reusable app-test workflow. [#2888]
- Add a generated class-heavy type-checking fixture to exercise concurrent
  type-checking scheduler performance on large recursive class structures. [#2777]

### Compatibility Notes
- Projects that import dependency modules by bare source module names may need
  to qualify those imports with the dependency name from `Build.act`;
  dependency `lib.act` modules can be imported as that dependency name itself.
  [#2914]
- C extension bindings that implement functions taking or returning Acton
  numeric primitive types may need to follow the new unboxed C signatures for
  bounded integers and floats instead of passing boxed wrapper pointers. [#2824]

## [0.27.0] - 2026-05-08

### Added
- Add precise content-hash based build output reuse throughout the compiler
  pipeline for optimal compilation [#2447, #2497, #2581, #2674]
  - Acton now decides whether previous typechecking results, generated build
    outputs, and downstream work are still valid from source and dependency
    content instead of relying on file modification times
  - Cached module interfaces record source hashes, module-level public and
    implementation hashes, and per-name source / public / implementation hashes
  - Per-name dependency hashes let the compiler track exactly which names a
    declaration depends on, so unrelated edits do not force whole modules or
    downstream dependents to be rebuilt
  - Public type-signature changes rerun front passes for affected downstream
    modules; implementation-only changes can refresh implementation hashes and
    rerun back passes / code generation without forcing unrelated typechecking
  - When hashes match, cached build output is reused directly instead of
    reparsing, re-typechecking, or regenerating work that is already fresh
- Add concurrent module compilation across the build graph. [#2524, #2527]
  - The compiler schedules modules as soon as their dependencies are ready,
    allowing independent parts of a project to typecheck in parallel
  - Front passes and back passes are separated, so dependent modules can start
    once an interface is available while normalization, C generation, and other
    back-end work continue in parallel
  - Ready modules are prioritized by critical path so large dependency branches
    do not leave available workers idle
  - This keeps project builds, watch mode, and LSP feedback responsive while
    still producing the same deterministic build outputs
- Add VS Code editor support through the Acton language server. [#2487, #2753]
  - The VS Code extension can now show Acton syntax and type errors inline,
    using the same parser and typechecker as `acton build`
  - Completion suggests attribute names, function and method argument names,
    and other relevant source-level names
  - Hover shows Acton information for names under the cursor
  - Editor state is kept in memory for fast lookups, so completion and
    diagnostics stay responsive while typechecking continues
- Add `acton doc` command for generating documentation [#2274, #2284, #2292,
  #2293, #2295]
  - Supports multiple output formats (text, markdown, HTML)
  - Default is to open browser into HTML docs when window environment is
    available, in terminal we fall back to colored text output. Use `acton doc
    -t` to force text / terminal output.
  - Plain `acton doc` will show module index in browser - for terminal output, a
    source file must be given, like `acton doc src/foo.act -t`
  - Text output is colored for output to TTY (terminal), piping output falls
    back to plain ASCII output. Also honors `NO_COLOR` env var
  - HTML supports:
    - colorized output of types etc
    - inter-module links to type definitions
    - explanatory tooltips for generic types
- Add optional chaining and forced unwrapping for optional values [#2672, #2726]
  - `person?.residence?.name` returns `None` when any step is `None`
  - `person!.residence!.name` raises `ValueError` when a required step is
    unexpectedly `None`
  - Both forms support attribute access and method calls via `?.` / `!.`, plus
    indexing and slicing via `?[...]` / `![...]`
- Add `acton sig` to inspect inferred type signatures using the same
  project-aware module and dependency resolution as `acton build`. [#2746]
  - Useful when an error says `foo.bar` does not have attribute `X`, since
    `acton sig foo.bar` resolves names like the compiler does: first as `bar`
    in module `foo`, then as module `foo.bar`
- Add docstring support throughout compiler and AST [#2282]
  - Parse docstrings in AST declarations [#2269, #2270, #2271, #2565, #2736]
  - Unescape docstrings in NameInfo
  - Allow module docstrings before imports
- Add short options support for argparse module [#2289]
- Add global command-line options support to actonc [#2291]
- Add new Hashable protocol and hash() builtin function [#2255]
  - Replace __hash__ method with new composable hashing approach
  - Types implement `.hash(self, hasher)` method to update a stateful hasher object
  - The hasher accumulates state from multiple fields: `self.x.hash(h); self.y.hash(h)`
  - Use the `hash()` function to get hash values: `h = hash(my_object)`
  - All built-in types implement Hashable protocol
  - Uses fast wyhash algorithm via Zig implementation
- Parser / Syntax errors are now prettier [#2306, #2307, #2309]
  - Replace basic error rendering with elegant unicode style using Diagnose library
  - Better structured error reporting using Megaparsec's ADT typed error system
- Improve error messages for type variable name violations
  - Clear hints explaining that single uppercase letters are reserved for type variables
  - Show cases possibilities of new parser error diagnostics
  - Plain ASCII example (in terminal is even prettier):
```
[error Parse error]: Invalid name (reserved for type variables)

     +--> test/syntaxerrors/err41.act@1:7-1:8
     |
   1 | class Z(value):
     :       ^
     :       `- invalid name 'Z'
     :
     | Hint: Single upper case character (optionally followed by digits) are reserved for type variables. Use a longer name.
-----+
```
- Improve string interpolation parsing [#2321]
  - String parsing has been rewritten from scratch
  - String interpolation now works by default in all string literals (no f-prefix required)
    - Both `"hello {name}"` and `f"hello {name}"` support interpolation
  - The change to interpolate normal strings is backwards **incompatible**, any
    strings containing curly braces now need to be escaped or be converted to
    raw strings, i.e. "{" -> "{{" or r"{"
  - Backwards compatibility for classic `%` operator style is currently
    maintained, i.e. NO interpolation is performed for `s = "hello %s, here is
    {}" % name`, so curly braces are treated literaly
    - NOTE: %-operator style formatting will be deprecated in the future
  - Parser support nested interpolation strings (thought the necessary rewrites
  - Properly handle escape sequences in interpolated strings
  - Support complex expressions in interpolations including slices (`{arr[1:3]}`)
  - Better error messages for malformed format specifications and many other cases
```
ERROR: [error Syntax error]: Empty format specifier after ':'
     ╭──▶ test@1:27-1:27
     │
   1 │ f"Unbalanced format {name:}:10}"
     •                            
     •                           ╰╸ Empty format specifier after ':'
─────╯
```
- Let `repr()` and `type()` accept optional values [#2373]
  - `repr(None)` returns `"None"` and `type(None)` returns `"None"`
  - More convenient than needing wrapper functions for optional values
- Add webex PR merge notification [#2372]
- Recognize projects by `Build.act` & `build.act.json` [#2358]
  - Accept `Build.act` (new ideal), `build.act.json` (common), or `Acton.toml` (existing)
  - Check for `src/` directory presence for robustness
- Allow any expression after `after` [#2342]
  - Previously limited to local functions, now supports method calls, actor methods, etc.
  - `after 1.5: obj.method()` and `after 0.1: remote_actor.action()` are now valid
- Add `utils/update-changelog.sh` script to update this file (`CHANGELOG.md`) using Claude - it's a good prompt!
- Allow logging of optional values [#2382]
  - Change logging data parameter type from `dict[str, value]` to `dict[str, ?value]`
  - Enables structured logging with None values like `{"user": None, "count": 42}`
- Add `acton build FILE` for file-oriented builds through the main CLI. [#2471,
  #2592]
- Add `acton build --watch` for fast edit/build feedback loops. [#2571]
  - Watch mode performs an initial project build and then keeps running,
    rebuilding automatically when source files change
  - Ordinary `.act` file edits use the incremental compiler scheduler, so
    unchanged modules, dependencies, and back-end work can be reused instead of
    rebuilding the whole project
  - Adding or removing source files, or changing `Build.act`, triggers project
    rediscovery so the build graph stays aligned with the project layout and
    dependency configuration
  - New edits supersede older in-flight work, which keeps the compiler
    responsive while a user is actively typing
  - Single-file watch is also supported with `acton build FILE --watch` or
    `acton FILE --watch`
  - `acton test --watch` uses the same machinery and reruns affected test
    modules after successful rebuilds
- Add `acton spec` commands for inspecting and updating `Build.act` as JSON.
  [#2534]
- Expand `acton pkg` package management [#2534, #2554, #2586, #2596]
  - `acton pkg update` downloads the package index
  - `acton pkg search` searches the local package index
  - `acton pkg add` can add packages by package name, archive URL, or GitHub
    repository URL
  - `acton pkg upgrade` updates dependencies with stored repository metadata
  - `acton zig-pkg add/remove` manages Zig package dependencies in `Build.act`
- Add project fingerprints to `Build.act` [#2634, #2681]
  - Fingerprints identify project lineage and are validated against the project
    name
  - This makes accidental project renames and dependency identity conflicts
    easier to detect
- Add local dependency overrides with `--dep NAME=PATH`. [#2555]
- Add release mode aliases [#2708, #2761]
  - `--release` and `--optimize=release` select `ReleaseFast`
  - `--release=safe`, `--release=small`, and `--release=fast` select
    `ReleaseSafe`, `ReleaseSmall`, and `ReleaseFast`
- Add `--jobs`, `--tty`, `--no-progress`, and `--timing` controls to the main
  `acton` CLI. [#2478, #2526, #2628]
- Add `--parse-ast` for compiler debugging. [#2541]
- Add JSON output for `acton test` and `acton test list`. [#2598]
- Add a content-hash based result cache for `acton test`. [#2651]
  - Test results can be reused when the tested module, its dependencies, and
    expected snapshot data have not changed
  - This makes repeated test runs much faster while still invalidating cached
    results when relevant source or dependency content changes
  - Use `acton test --no-cache` to bypass the cache and force selected tests to
    rerun
- Add `acton test --show-log` to always print captured test logs. [#2408]
- Add `acton test --accept` as an alias for accepting snapshot / golden
  output. [#2584]
- Add `acton test stress` mode for repeated concurrent test execution.
  [#2683, #2691, #2692, #2694]
  - `--stress-workers` controls the worker count
  - Stress output shows mixed outcomes and phase coverage while running
- Add test capability tags with `testing.require()` and `acton test --tag`.
  [#2655]
- Add `--min-time`, `--max-time`, `--min-iter`, and `--max-iter` controls for
  test runs. [#2467, #2408]
- Add `u1`, `u8`, `i8`, and builtin `i64` support. [#2532, #2519]
- Add `list.count()` method. [#2521]
- Add JSON encoding / decoding for list values at the document root. [#2508]
- Add `xml.Node.encode(pretty=True)` for pretty XML output. [#2512]
- Add URI `quote()` and `unquote()` helpers. [#2719]
- Add HTTPS server and TLS listener support. [#2576]
- Add an Acton LLDB plugin for debugging Acton programs. [#2520]
  - Adds `acton bt`, `acton locals`, `acton demangle`, and `acton break`
    commands inside LLDB
  - Shows filtered, Acton-demangled backtraces with argument values instead of
    forcing users to read raw generated C symbol names
  - Prints locals with Acton names and value summaries, including strings,
    boxed values, objects, actors, classes, and generic value slots
  - Supports Acton source breakpoints like `acton break src/main.act:42`
- Add container image builds for Acton Debian packages. [#1404]
- Add `PROFILE` build option to the Makefile. [#2664]
- `re.match()` now accepts an optional `start_pos` to begin scanning at an
  offset. [#2569]

### Changed
- Move total build graph construction, dependency builds, and generated
  build.zig / build.zig.zon dependency wiring into the compiler. [#2550,
  #2551]
- Use f-strings throughout standard library [#2297, #2290]
- Improve process environment handling [#2298]
  - Inherit PATH when custom environment is provided
- Enhance ecosystem lift process with additional documentation [#2272, #2288]
- Extend QuickType with effect output for better comprehension translation [#2267]
- Improve acton.rts.sleep platform coverage [#2303]
- Switch to use new hash() function instead of __hash__ [#2255]
- Remove __hash__ special method in favor of hash() builtin [#2304]
- Rename `docs/acton-by-example` to `docs/acton-guide` [#2313]
- Adopt Zig optimization levels in Acton [#2362]
  - Replace `--dev` flag with `--optimize` accepting: Debug, ReleaseSafe, ReleaseSmall, ReleaseFast
  - Change default from ReleaseFast to Debug (matching Zig's default)
  - `--dev` maps to Debug for backward compatibility, new `--release` maps to ReleaseFast
- Simplify command-line parser structure [#2367]
- Remove deprecated `--dev` option [#2366]
- Revamp `actonc` debug / verbose mode [#2354]
- Avoid writing `.ty` files in Types.reconstruct [#2357]
- Remove unused sysLib & projLib fields from compiler Paths [#2385]
  - Cleanup remnants from pre-Zig build system migration
- Simplify Webex PR merge notification & handle escapes [#2376, #2384, #2507]
  - Improve message formatting and environment variable handling
- Retire the Acton-written CLI and make the Haskell compiler package provide
  the `acton` executable directly. [#2607]
  - `acton`, package management, testing, LSP, and compiler scheduling now use
    shared compiler code
  - The old `actonc` implementation has been renamed to the `acton` compiler
    package
- Require `Build.act` for projects and require `name` and `fingerprint` in
  root project build files. [#2643, #2644]
- Stabilize public interface hashes, include qualified free names in name
  hashing, and preserve full source locations in cached interfaces. [#2578,
  #2747, #2752]
- Validate cached `.ty` files with source metadata and treat version, compiler,
  and dependency mismatches as recoverable stale cache entries. [#2440, #2717,
  #2718]
- Defer full parsing until after project discovery. [#2742]
- Pass explicit module selections into generated Zig builds so dependency builds
  only build the modules selected by the compiler. [#2666]
- Use canonical dependency roots in generated `build.zig.zon` files and isolate
  transitive Zig dependency names. [#2690, #2696]
- Upgrade the bundled Zig toolchain to 0.15.2. [#2590, #2594]
- Use architecture-based default CPU settings for Zig targets. [#2574]
- Rename `--ignore-compiler` to `--ignore-compiler-version` and make compiler
  version / mtime mismatches explicit stale-cache checks. [#2568, #2573,
  #2608, #2609]
- Move generated C line directives behind `--dbg-no-lines`. [#2518]
- Enable larger parallel GHC nurseries for compiler builds. [#2522]
- Use HashMaps for imported type environments. [#2517]
- Update the `acton new` project template. [#2589]
- Track build cache growth with periodic checks. [#2475]
- Make snapshot testing use `snapshots/expected` and `snapshots/output`
  directories instead of the older golden layout. [#2620]
- Make `acton test --name` regex based. [#2616]
- Store discovered test metadata in `.ty` headers so test discovery can reuse
  cached interfaces. [#2636]
- Show cached test failures by default while keeping cached successes hidden.
  [#2557]
- Align test progress with build progress, use project-qualified module names
  in progress output, and adapt progress width/timer fields to terminal width.
  [#2618, #2619, #2628, #2665, #2667, #2682, #2731]
- Use the provided `logging.Handler` in HTTP server actors. [#2698]
- Set empty XML node `text` and `tail` values to `None`. [#2509]
- Make `file.mkdir()` and `file.rmdir()` idempotent. [#2477]
- Use `mkdtemp` semantics for temporary directory creation. [#2693]
- Prebuild one-byte ASCII strings to reduce allocation churn. [#2705]
- Use common dependency builds to avoid redundant rebuilds and guard root-pin
  warnings behind `--quiet`. [#2649, #2653]

### Removed
- Remove numpy support from the compiler, parser, stdlib, and tests. [#2413]
- Remove the old explicit stub compilation mode. [#2414]
- Remove the old Acton-written `acton.act` CLI implementation after moving CLI
  functionality into the compiler package. [#2607]

### Fixed
- Fix string 'in' operator for substrings found at position 0 [#2280]
- Fix unintended dependency on complete scope when scanning __init__ for attributes [#2285]
- Ensure lambda-bound variables are in scope when comprehensions are translated [#2267]
- Default print diff for testing.assertEqual failure [#2260]
- Fix VERSION substitution in Homebrew PR creation [#2266]
- Fix escaped braces in strings at position 0 [#2370]
  - Escaped braces `{{` and `}}` at start of strings were incorrectly parsed as interpolation
  - Now correctly converts `"{{a}}"` to `"{a}"` and handles mixed cases like `"{{hello}} {world}"`
- Fix actor constructor alias resolution [#2365]
  - Aliased actors from imports (`from worker import Worker`) now correctly generate module-prefixed constructors
  - Fixes issues with builtin actors like `StringDecoder` and explicit aliased imports
- Fix `.endswith()` for strings shorter than needle [#2348]
  - Prevent out-of-bounds memory access when haystack is shorter than needle
- Fix `acton version` command structure [#2363]
- Avoid superfluous rebuilds for actonc [#2349]
- Replace `$FORMAT` macro with C function [#2327]
- Fix "2320" error [#2323]
- Fix Hashable protocol implementation [#2255]
  - Correct zig bytes definition
  - Fix issues with bytes containing NUL character
- Fix solver handling of generic tuples, top-level constraint solving,
  skolemized type variables, scoped constraints, optional bounds, and coerced
  index targets. [#2319, #2332, #2339, #2438, #2564, #2570, #2587, #2603,
  #2624, #2661, #2675]
- Accept four or five quotes at the end of triple-quoted strings. [#2388]
- Improve `str.__repr__()` to escape braces correctly and handle quoted
  strings. [#2386]
- Fix unclosed string parser diagnostics. [#2486]
- Escape generated C identifiers that became keywords in C23. [#2480]
- Fix Unicode handling in regular expressions. [#2540, #2553]
- Fix parsing, inference, and code generation for negative integer literals,
  including the most negative `i64` value. [#2492, #2543]
- Infer `bigint` for integer literals outside the `i64` range. [#2519]
- Fix `argparse` defaults for list arguments and preserve rest arguments after
  `--`. [#2473, #2580]
- Fix boolean singleton use and `None` checks in arbitrary boolean contexts.
  [#2485, #2491]
- Fix `bytes.startswith()` end-bound checks. [#2410]
- Fix `bytes.split()` and `bytearray.split()` for empty separator edge cases.
  [#2453]
- Fix tuple printing when tuple values contain `None`. [#2430]
- Implement `__repr__()` for exceptions. [#2421]
- Fix printing lists that contain optional elements. [#2613]
- Fix violations of the UTF-8 invariant when creating strings. [#2455]
- Fix UTF-8 character / byte offset handling in string partitioning. [#2676]
- Fix `process.pid()` after the process has exited. [#2405]
- Fix process and build output handling for paths containing spaces. [#2516]
- Fix UTF-8 handling in accepted golden test output. [#2593]
- Fix JSON encoding of fixed-size integer values. [#2530]
- Fix XML parse errors to use `XmlParseError` instead of generic runtime
  errors. [#2420]
- Fix XML special character escaping, CDATA decoding, UTF-8 handling, and
  prefixed attribute decoding. [#2422, #2433]
- Fix HTTP response callbacks to pass headers and treat header defaults
  case-insensitively. [#2448]
- Validate malformed HTTP requests and responses instead of accepting invalid
  input or crashing during decode. [#2454, #2457]
- Fix `is not None` lowering and optional narrowing through comprehension head
  expressions. [#2412, #2402, #2720]
- Fix sequential flow analysis around `$RAISE`. [#2401]
- Fix `while ... else` handling and reevaluate effectful loop conditions each
  iteration. [#2464, #2466]
- Fix `and` / `or` expressions when unboxing is involved. [#2465]
- Fix type casts to unboxable values during code generation. [#2479]
- Fix conversion of dot selections with partially aliased import chains. [#2700]
- Fix term substitution when the substitution range and domain overlap. [#2701]
- Fix lambda lifting and CPS edge cases around converted closure types and
  nested control flow. [#2709, #2735, #2737]
- Fix class attribute initialization checks and improve diagnostics for
  uninitialized attributes. [#2391]
- Fix class-level and cyclic protocol witness handling. [#2484, #2488, #2556]
- Fix class instance handling of type-parameter witnesses and prevent static
  methods from being invoked on instances. [#2623]
- Fix conversion of `Self` in protocol methods after moving protocol conversion
  before constraint solving. [#2632]
- Fix optional equality and optional-chain type inference edge cases. [#2716,
  #2672, #2726]
- Fix private imported names leaking through interfaces. [#2567, #2752]
- Fix actor `self` checks and discovered actor test wrappers. [#2514, #2535]
- Fix malformed module top-level statements by restricting modules to
  declarations, imports, and assignments. [#2728]
- Fix generated name collisions by prefixing generated names with the top-level
  name. [#2729]
- Fix stale transitive dependencies after import renames. [#2727]
- Fix transitive imports for cached modules. [#2677]
- Fix missing dependency name hashes by treating them as stale cache entries.
  [#2637]
- Fix dependency cache invalidation when a path from `--syspath` changes.
  [#2510]
- Fix dependency override handling for declared dependencies. [#2555]
- Validate local `--dep` paths as Acton project roots. [#2638]
- Rework dependency downloads and honor `http_proxy`. [#2640]
- Fetch transitive remote dependencies reachable through path dependencies
  before project discovery. [#2668]
- Fix stale implementation refreshes when an interface hash is missing. [#2674]
- Fix orphaned module artifacts after modules are removed. [#2633]
- Preserve normal and test root stubs and prune orphaned binary executables.
  [#2265, #2505, #2538]
- Fix relative / absolute path handling for build files and build.zig.zon
  syspath entries. [#2493, #2495]
- Skip Zig builds for dependency projects when only Acton interface artifacts
  are needed. [#2496]
- Fix `Build.act` null handling and unused dependency builds. [#2539, #2557]
- Force recompilation when an alternate output directory is selected. [#2513]
- Fix `acton --parse` output. [#2536]
- Fix `acton build` handling after Zig toolchain upgrades. [#2595]
- Improve error handling for compiler back passes. [#2597]
- Fix LSP stdout framing corruption. [#2629]
- Fix RTS message waiting so actors are not missed between waiting states and
  message delivery. [#2689]
- Clean up libuv file requests to avoid stale request state. [#2695]
- Work around macOS 26.4 command-line tools breaking Zig and set
  `DEVELOPER_DIR=/dev/null` for actondb on macOS. [#2715, #2756]
- Restore the Zig dist target. [#2745]
- Delete an accidental root-level copy of `Types.hs`. [#2739]

### Documentation
- Add ecosystem lift process documentation
- Add Hashable protocol documentation to Acton Guide. [#2310]
- Add actor `self`, collection comprehension, and guide organization updates.
  [#2314, #2315, #2316, #2318]
- Add Acton developer guide covering repository layout, build flow, compiler
  passes, runtime, and testing internals. [#2566]
- Reshape the Acton Guide around task-oriented language, project, testing, and
  stdlib documentation. [#2734, #2740, #2750]
- Document optional chaining and forced unwrapping. [#2722, #2732]
- Document class initialization rules and improved uninitialized attribute
  diagnostics. [#2391]
- Document project fingerprints and the `Build.act` project format. [#2634,
  #2644]
- Document incremental compilation and content hashing. [#2610]
- Document RTS backtrace debugging arguments. [#2615]
- Explain constraint errors with rendered signatures. [#2751]
- Clarify Acton lock ownership responsibilities. [#2678]
- Update Ask Acton vector store data when the guide changes. [#2748]

### Testing / CI
- Support test discovery of actors [#2337]
  - Recognize test actors without needing wrapper functions
  - Compiler generates wrappers automatically for discovered test actors
  - Remove old test types (sync/async/env test functions)
- Update macOS CI to include macos-15 x86_64/aarch64 and macos-26 arm64, and
  drop macos-14 to keep the PR matrix small. [#2511, #2583]
- Test run MUSL executables on Linux [#2355]
- Test http2, netclics, zlib, netcli applications [#2338, #2331, #2324]
- Add self name check for actors [#2317]
- Add more parser / syntax error test cases [#2308]
- Stop testing Debian 10 [#2352]
- Drop Debian 11 from test-linux CI matrix [#2588]
  - this means we do not test / support Debian 11 as a OS dist for developing Acton itself
  - Debian 11 is still a valid run time target for Acton programs
    - run-linux still covers compiling & running Acton programs on Debian 11
- Support multiple files for compiler testing framework [#2363]
  - Accumulate environment from modules to support imports
- Add compiler pass golden tests for parse, kind, type, normalize, deactorize,
  CPS, lambda lift, boxing, header generation, C generation, and signatures.
  [#2548]
- Add incremental rebuild regression tests with stable sanitized hash output.
  [#2503, #2506, #2581, #2631]
- Add snapshot testing coverage and cache validation for expected snapshot
  metadata. [#2639, #2679]
- Add stress testing fixtures with racy and crashing FFI examples. [#2683]
- Add TLS stdlib tests and an HTTPS server test fixture. [#2572, #2576]
- Add ecosystem and ACTMF application tests. [#2641, #2548]
- Add more ecosystem applications to CI coverage. [#2641]
- Add Linux container image builds from Debian packages. [#1404]
- Build Debian packages on Ubuntu 22.04 and fix stack usage in build-debs.
  [#2647, #2652]
- Allow Telemetrify failures while macOS 26 support settles. [#2585]
- Drop the shared Acton cache from CI. [#2605]
- Drop Telemetrify from CI. [#2749]
- Add build.zig generated-file gitignores. [#2656]
- Close golden files after reading them during tests. [#2617]
- Update GitHub Actions dependencies including checkout, cache,
  upload/download-artifact, create-pull-request, Docker build actions, and
  release-note extraction actions. [#2415, #2429, #2498, #2499, #2537,
  #2544, #2558, #2559, #2560, #2561, #2669, #2670, #2684, #2685, #2686,
  #2687, #2591, #2754, #2755]


## [0.26.0] - 2025-06-02

### Added
- Add list, set, and dict comprehensions [#2258]
- Add CLAUDE.md files for AI assistant guidance [#2262]
  - Component-specific development guides
  - Code style guidelines and best practices
- Add Claude PR Assistant GitHub Actions workflow [#2261]

### Changed
- Expand numpy test suite [#2259]
- Update install docs to remove architecture restrictions for APT repository [#2253]

### Fixed
- Fix cosmetic race condition in actor waiting queue operations [#2254]
  - Ensure atomic setting of waitsfor link when entering waiting state
- Fix handling of NotImplemented extension annotations [#2256]
  - Keep annotations until CodeGen for proper constructor generation

### Documentation
- Document changelog update process before releases
- Remove arch=amd64 restriction from APT repository documentation

## [0.25.0] - 2025-04-23

### Added
- Acton Vim plugin for syntax highlighting & indent, see
  https://github.com/actonlang/vim-acton
- Add `crypto.hash.md5` module for MD5 hashing
  - supports incremental updates and one-shot
- Add `bytes.from_hex()` & `bytes.hex()` for hex encoding/decoding of bytes
- Add `.str_ms()` to `time.Duration`
- Add `max_def` and `min_def` functions that require a default argument
  - Unlike max() & min(), these functions require a default value that is
    returned when the input iterable is empty
    - `max_def([1, 2, 3], -1)` returns 3
    - `max_def([], -1)` returns -1
- Add `re.split()` function to split strings based on regular expressions
  - `re.split(" +", "a  b   c")` returns `["a", "b", "c"]`
- Add support for golden testing in the `testing` module
  - Test functions can return a `str` to be compared against stored golden values
  - `acton test` will show actual vs expected golden value
  - Golden values are stored in `test/golden/MODULE/TEST_NAME`
  - Update expected values with `--golden-update`
- Unmangle actor class names in logging
- Add `--no-threads` option to compile single-threaded applications
- Set minimum thread stack size to 8MB to avoid stack overflows
- Add better documentation for integer types in the guide
- Add `__name__` variable containing current module name
- Add `complex.from_real_imag()` function to create complex numbers
- Add support for complex numbers as dictionary keys
- Add proper implementation of the Logical protocol for integers
- Add URI parsing module for handling HTTP URLs and other URIs
- Add `--list-imports` option to actonc to show imported modules
- Add a ConsoleSink to the logging module
- Capture log messages in tests for easier troubleshooting
- Add diff module for comparing strings
  - Support for unified diff format with customizable context headers and colors
- Add GitHub Action to create new releases automatically
- Add support for ALPN (Application-Layer Protocol Negotiation) in TLS

### Changed
- Dict & Mapping methods `get` and `pop` now return `None` when key is not
  found, instead of throwing KeyError
  - Use new `get_def` & `pop_def` for explicit default values
- Automatic backtrace printing on crashes disabled on non-Linux platforms
  - LLDB on MacOS often hangs, so automatic backtrace printing is disabled
- Make module paths in type error messages clickable for easier navigation
- Improve `RunProcess` handling to properly await EOF for stdout/stderr
- Disable garbage collection during package upgrade operations to improve performance
- Silence build lock messages for dependency builds to reduce output noise
- Use development mode (`--dev`) to build dependencies in test command
- Don't store protocol witnesses in class attributes, push further into methods instead
- Upgrade tlsuv library to v0.33.4 for improved TLS support
- Enhance package dependency handling with support for transitive dependencies
- Use a global dependencies directory in `~/.cache` for better dependency management
- Improve testing output with deduplication of stdout/stderr messages
- Colorize error messages for better readability
- Reintroduce `--tempdir` option to actonc for manual control of temporary files
- Allow integers to overflow for fixed-size integer types (i16, i32, i64, etc.)
- Use diff for golden testing when outputs don't match
- Rename common.mk to version.mk to better reflect its purpose
- Make del operator idempotent for lists and dictionaries

### Fixed
- Fix type conversion between `u16` and `int`
- Fix XML default namespace parsing
- Fix error handling in process actor
  - Process signals are now ignored if process has exited
  - Better error handling around stdin/stdout/stderr operations
- Fix volatile variables in try-except blocks to avoid compiler optimization
  issues impacting control flow
- Fix string format in `time.DateTime`'s RFC1123 format (month was off by one)
- Improve error messages with better source location information
  - Added location details for "Missing constraint" errors
  - Added location details for "missing tuple component" errors
  - Better error reporting when class method's first parameter doesn't match Self type
- Fix dictionary iteration in relation context
- Fix constructor functions for bounded integer types
- Fix CPS transformation for nested lambdas with preprocessing requirements
- Fix handling of main project local dependency overrides
- Fix `zip()` function implementation
- Fix left shift operator (`<<`) for integers
- Fix XML encoding to properly handle UTF-8
- Fix TCP connection close to properly mark socket as invalid
- Fix hash function to avoid signed overflow undefined behavior
- Fix depth subtyping for builtin collections (list, dict, set)
- Fix discovery of root actor based on name
- Fix `acton test --name` to correctly filter tests by name
- Fix string allocation in `B_str` to properly account for byte length
- Fix package upgrade correctness
- Fix handling of XML comments during parsing
- Fix main project dependencies in build.zig.zon
- Fix polarity improvement handling in type solver
- Fix exception handling in iterate-relation context
- Fix `free()` behavior (now a no-op in GC environment)
- Fix race condition in actor waiting queue operations
- Optimize f-string parsing for better performance

### Testing / CI
- Add macos-aarch64 tip release build
- Stop testing on Ubuntu 18.04
- Install gdb in test-app environment for better crash analysis
- Separate caches for Acton build and Stack/GHC in CI to avoid cache thrashing
- Add caching for Linux ARM64 builds to improve CI speed
- Ensure uniqueness of test artifact names to prevent collisions
- Add support for Linux on ARM64 (aarch64) in CI
- Add test of respnet (a real-world Acton application) to CI
- Add testing on Ubuntu 24.04 for ARM64
- Use artifact upload/download v4 for better performance
- Add tests for all compiler passes
- Await cache cleaning to avoid race conditions


## [0.24.1] (2024-11-09)

## Added
- It is now possible to compare actors with `if a is b`
  - This is a stop gap measure.
  - Equality comparison requires the `Eq` protocol and this awaits the planned
    actor / class unification work

## Changed
- Change `TCPListenConnection` callback `on_error(c, error: str)` to
  `on_listen(c, error: ?str)`. Previously, the `on_error()` callback was called
  if there was an error establishing the listening connection. It is now also
  called in the positive case, when we have successfully established the
  listening connection. If the `error` argument is `None`, all went well whereas
  if it is set, there was an error.

## Fixed
- Dependencies are now idempotently fetched, i.e. if we first look if we already
  have the configured hash locally and use that. We only fetch it if we don't
  have a dependency locally.
  - Previously, `acton build` would effectively require an Internet connection,
    which is now fixed. Like now, you can do `acton fetch` in a repo to fetch
    all dependencies locally and from there on you can work in "airplane mode".
- Dependency hash mismatch is now correctly checked and treated as an error.

### Testing / CI / Build
- TCP tests have been rewritten to use the new `TCPListenConnection` `on_listen`
  callback to properly sequence the test so we first establish the server and
  then start the client. This removes a racy condition which lead to flaky test
  failures.
- Stopped testing on MacOS 12, which is EoL.


## [0.24.0] (2024-11-05)

Acton now supports package dependencies and has a package manager to work with
these, fetching and building them. There are new docs at https://acton.guide
It's now possible to write Acton low level code in Zig, in addition to C.

## Added
- New docs: https://acton.guide
  - Starting point was the Acton-by-Example and it's been improved from there
    with new content and updates of existing pages
  - New top level structure making it easier to navigate
  - Includes a guide on how to integrate a C library
- Package management!
  - Acton now supports adding dependencies on other packages, either in a local
    path or to be downloaded from the Internet.
  - New commands, `acton pkg add` etc to manage dependencies, see
    https://acton.guide for more
  - This largely relies on the Zig package manager and the Zig build system
  - It is also possible to add a Zig package dependency in an Acton project in
    order to enable the integration with Zig / C / C++ libraries
- Lots of improvements around the build system
  - Upgrade to Zig v0.13
  - Avoid anonymousDependency which is deprecated in newer Zig versions
  - Materialize build.zig on disk, to allow customization, like adding
    dependencies
  - Send deps as zig CLI arguments instead of hacking builder imports
  - Remove old extra headers, now included in Zig 0.13
- Add `any()` and `all()` - does what it sounds like
  - These were previously removed due to a bug but are now brought back
- `json.encode()` now has a `pretty` option to enable pretty printing
- `file.ReadFile()` & `file.WriteFile()` now support taking an advisory lock on
  Linux and MacOS
- `acton` now takes a project lock before compiling to avoid races
- Revamped zig build caching, separating the local and global cache
  - Only the local one is automatically periodically cleaned
- Add support for writing Acton modules in Zig
  - It is now possible to write functions in Zig, thus making the entire Zig
    ecosystem potentially reachable with ease
- Add new `base64` module to stdlib
  - It is built on the Zig stdlib `base64` functions
- Allow naming overlap in hierarchical modules
  - It is now possible to have a module `foo` (src/foo.act) and a `foo.bar`
    (src/foo/bar.act), which would previously conflict and yield a compilation
    error.
- Improved source location error messages
- Upgraded to Haskell GHC 9.6.6

## Changed
- Add `remote_close` callback to TCPConnection / TCPListenConnection &
  TLSconnection
- Use `OSError` instead of `RuntimeError` for general exceptions in the `file`
  module functions and classes
- `argparse` `--help` now shows help for the most specific cmd
- Remove worked thread CPU affinity to get compile speedup
  - This is primarily as a workaround for slow Zig builds. For `acton build` we
    run the acton compiler `actonc` and eventually `zig build`. Zig gets the
    number of parallel worker threads to run by inspecting its affinity. When
    started by Acton, it inherits the affinity of the worker thread that started
    it.
  - CPU affinity is probably a win for server workloads, so this is a
    regression, but for desktop apps, it likely workb setter not pinning to CPU
    cores
    
## Fixed
- Fixed scope extension to handle accessing variables in else defined in try
- Fixed CPS'ed __init__ so we can correctly instantiate actors in class init
- Fixed passing function with mut effect to actor
  - The actor seal leak detection would incorrectly trigger. We need a better
    detector, until then the check is removed.
- Fix returning fixed size integer
  - The recent unboxing code misbehaved in some situations when trying to return
    a fixed size integer from a function
- Fix assert(Not)Equal
  - Now actually works for None values, would previously only compare the values
    if they were not-None
- Fix qualified name checking, so we can properly detect method invocation via
  class name even for imported classes
  - This was an issue when importing a module and trying to call a @staticmethod
    on a class

## Testing / CI / Build
- Stopped building the vendored libraries we ship, they are now shipped as
  source and compiled on demand
- Force hermetic build on MacOS
  - Avoids pulling in system libraries
- Simplify actondb build
- Add dependabot config for updating GitHub Actions workflows
- Add test on macos-15
- Test other Acton apps in main Acton repo CI


## [0.23.0] (2024-08-13)

## Added
- More unboxing of fixed size integers
  - Function local variables are unboxed
  - Passing fixed size integers as arguments between functions is also unboxed
  - This adds an extra pass to the compiler to handle boxing and unboxing
  - For some programs, the code is now pretty much optimal
    - For example, the C code generated from `test/perf/src/dct.act` looks
      pretty much as one would write it by hand and thus runs at about the
      "speed of C". It does 0 mallocs and runs about 20x faster than before
      unboxing (depending a bit on computer).
  - class and actor attributes are still boxed
    - This is likely the most important future work around unboxing since
      individual mallocs for class & actor attributes typically account for a
      the lion's share of GC pressure
    - It is challenging around generics though
- New `Set.update()` method to add items to a set from an iterable, such as a
  list or another set
- Added `--module` argument to `acton test` to select module to test
  - For example, `acton test --module foo` to only run tests in module foo
- Improved printing of test results for test modules that crashed
  - The error is now printed for each individual test in the test module
- Added `list.index(val, start=0, stop: ?int)` to get the first index of an
  element in a list. It can be constrained through the start and stop
  parameters.

## Changed
- `re.match()` now returns `Match` object where the group is `list[?str]`. It
  used to be `list[str]` but it is possible to have groups that do not match on
  anything and so `?str` is the correct type. This applies both for named groups
  and normal numbered groups.
  - For example, consider `foo((123)|bar)` which matches either `foo123` or
    `foobar`. The inner `(123)` group is ORed and so it will have no match for
    `foobar`, thus we get the result `m.group = ["foobar", "bar", None]`
- `set.pop()` now throws `ValueError` for an empty set

## Fixed
- Fixed tuple type inference
  - Tuples with named fields can now be properly type inferred
- `acton test perf` now limits concurrency to 1 to get better results
- Fix `str.strip()` on empty strings, it would previously return `\n` but now
  returns an empty string as it should
- Fixes crash in `re.match()` for groups with no matches, which previously
  resulted in `SEGFAULT`
  - For example, consider `foo((123)|bar)` which matches either `foo123` or
    `foobar`. The inner `(123)` group is ORed and so it will have no match for
    `foobar`, thus we get the result `m.group = ["foobar", "bar", None]`
    - This would previously crash but we now properly check the result values
- Fix str slicing when range is 0 length which would previously `SIGILL`
  - For example, for `a = "foobar"` if we would try to access `a[23:]`, there is
    no character 23 and so the length of the slice is 0 which would trigger a
    `SIGILL` when compiled in `--dev` mode (which comes with lots of extra
    UBsan)
- Fix dict corruption issue when deleting items #1805
- `set.pop()` now does not crash for an empty list (it threw NULL before)
- Fix decoding of buffered test output

### Testing / CI
- Added performance test to CI
  - This runs on a dedicated computer, a laptop in Kristian's rack at home
  - Runs `acton test perf` in `test/perf` which currently only includes the
    `dct` program
    - Simply add more test programs to the `test/perf` project to have them run
  - The testing procedure is as follow:
    - The CI test checks out the tests from the feature branch, so it will
      always be the latest version of the test itself
    - The latest tip release from acton main branch is installed and used to
      compile the `test/perf` project
    - `acton test perf --record` is used to run the test and record the result,
      which will act as the baseline
    - The acton release from the local feature branch is then installed (fetched
      as artifact from the `build-debs` job)
    - `acton test perf` is now run, which will run with the latest version and
      compare the results against the baseline
    - We do not currently inspect the results to give a pass / fail score,
      they're just printed in the CI output for a human to look at
    - Natural variance seems to hover around +-5%, which feels OK
- Revamp PR testing to run on small set of platforms and run a nightly scheduled
  test job that includes all platforms that were previously in the PR jobs
  - This was triggered by the number of platforms reaching a higher number which
    in turn has led to more cached data and as the GitHub Actions runner cache
    is limited to 10GB, we hit the limit and got churn which meant that there
    were always slow jobs. By reducing the number of PR jobs, they can continue
    to run cached whereas the nightly jobs can run without a cache.
- Stop CI testing on MacOS 11 as it has been deprecated by Github
- Start CI testing on Ubuntu 24.04
- Stop CI testing on Ubuntu 23.04 and 23.10 as they are EoL
- Temporary fix of building Acton by using our own mirror for the Zig tar ball.
  We are using a particular nightly v0.12.0 build that is no longer available
  for download from ziglang.org and so we now mirror it ourselves. This affects
  both builds in CI and local builds.
- Fix GitHub Actions to run on Ubuntu 18.04
  - The artifact download action uses Node.JS to run and as GitHub has imposed
    constraints and new defaults, this has been magically updated to use a newer
    version of Node.JS than before. The newer Node version is compiled using
    glibc 2.28 and that's too new for Ubuntu 18.04, so the end result is that
    you basically can't use the common GitHub Actions with Ubuntu 18.04 or
    similar older distros. What a weird way to treat your CI users by GitHub!?
    Anyhow, we work around this by explicitly enabling the use of the old Node
    again.
- Add caching for test-external-projects of C object files & archives


## [0.22.0] (2024-04-14)
Support for Windows and continued improvements for `acton test`! Internally the
biggest change is the removal of link time redirection of malloc, which opens up
for more flexible memory management.

### Added
- Acton programs now run on Windows!
  - It is now possible to compile Acton programs for Windows, both x86_64 and
    aarch64, although since Acton itself (compiler etc) is not available on
    Windows, only cross-compilation from MacOS or Linux is possible.
  - Use `acton --target aarch64-windows-gnu examples/helloworld.act` to produce
    `examples/helloworld.exe` which can be run on Windows
  - Acton applications compiled for Windows are single threaded
  - termios related terminal settings, is not supported on Windows
- Acton RTS now supports actor cleanup through GC finalization
  - Define a `action def __cleanup__():` action on your actor and it will be run
    when the actor is about to be garbage collected
- `acton build` now builds dependencies in `deps/` before building the main
  project
- `acton test` now excludes the time spent in GC from test times
  - This is probably somewhat approximate and not super accurate, in particular
    for tests with very short test durations
- `acton test perf` is now expanded and support all kinds of tests (previously
  only unit tests were supported)
  - some memory usage is printed alongside timing information
  - GC is run explicitly during perf test to get better memory usage stats but
    it also slows things down a bit, in particular for very short duration tests
- `acton test perf --record` can save a performance snapshot to disk
  - Subsequent invocations of `acton test perf` will back the data from disk and
    display a comparison with percentage diff
- AbE: testing documentation is much improved!
- `acton --only-build` performs only the low level build from .C source,
  skipping compilation of .act files. This can be used if you want to modify the
  C source by hand and still leverage the low level builder to perform the build.
- `file.FS.cwd()` to get current working directory
- `file.join_path()` to join path components
- Link time redirection of malloc & friends is now removed. All malloc calls are
  instead explicit, either directly to `GC_MALLOC` or via `acton_malloc` which
  is our own malloc function which is runtime reconfigurable. While there is no
  usage of malloc directly from our code, it is now possible to do manual
  memory management mixed with GC managed memory.
  - As before, module constants are placed in the regular heap, so that the GC
    does not have to scan it.
  - Many string formatting functions have been reshaped since `asprintf` does an
    implicit malloc, which we must either free or avoid. As a result, we now
    copy less data around, which speeds things up.
- `process.Process` now takes an optional timeout argument to stop the process
- New `process.RunProcess` that waits for a process to exit and then reports to
  a callback with the buffered output from stdout / stderr
  - This can provide a simpler interface than `process.Process` if you just want
    to wait for the process to finish running before starting to parse its
    output as you'll get a single invokation and the full output rather than
    receive it piecemeal
- Add `.unix_s()` `.unix_ms()` `.unix_us()` `.unix_ns()` to `time.Instant`
  - To get a Unix timestamp (seconds since 1970-01-01 00:00:00), as seconds,
    milliseconds, microseconds or nanoseconds respectively
- `env.is_tty()` to check if stdout is a TTY
- `acton.rts.start_gc_performance_measurement()` to start a GC perf measurement
- `acton.rts.get_gc_time()` to get the GC timings
- `env.is_tty()` to check if stdout is a TTY
- `env.set_stdin(canonical: bool, echo: bool)` to set stdin options
  - `canonical` is the default mode which is line buffered where the OS /
    terminal offers line editing capabilities and we only receive the input ones
    carriage return is hit
  - setting `env.set_stdin(canonical=False)` turns stdin into non-canonical mode
    where each character as entered is immediately forwarded to the stdin
    callback so we can react to it, great for interactive applications!
  - `echo` enables (the default) or disables echoing of characters
- `term` improvements:
  - More grey shades
  - `term.clear` && `term.top` to clear and move cursor to top
- `http.Client.close()` to explicitly close a connection
- Single threaded RTS mode, only used by Windows for now

### Changed
- The work dir and environment arguments of `process.Process` have been moved to
  the end as they are optional, making it possible to invoke with fewer args
- Tests run by `acton test` are now compiled with `--dev` and thus have C
  asserts enabled, similarly the test.hs that drives the test in the Acton repo
  now compile with `--dev` to get C asserts
- `acton test` now runs test for at least 50ms
- `acton test perf` now runs test for at least 1s
- Rename `--only-act` to `--skip-build`
- Acton build cache now uses up to 15GB instead of 5GB

### Removed
- `actonc` no longer supports `--no-zigbuild` / `--zigbuild` (it's now the
  default/only choice). It hasn't been tested in quite some time now and the zig
  build system works well enough that there is basically no reason to keep the
  old system around.
- `actonc` no longer accepts `--cc` since we now always build using the zig
  build system which implies the clang version that Zig ships.
- `actonc` no longer supports explicit `--stub` compilation, use `--auto-stub`

### Fixed
- `key` argument in `KeyError(key)` is now of type `value`, not `list[None]`
  which it was previously incorrect inferred as
- `file.WriteFile.write()` now truncates file to avoid leftover tail of old
  content
- `time.Stopwatch().reset()` now works
- Test crashes are now handled
  - If the test program (e.g. `._test_foo`) crashes from an assert or similar,
    the top test runner now captures this and reflects it in the output
- Correct dependency path computation in builder
- Makefile now more idempotent to avoid building when nothing has changed

### Testing / CI
- Test on MacOS 14 on Apple M1 / arm64 / aarch64
- Many tests are now repeatedly 100 times to give some idea of stability


## [0.21.0] (2024-03-13)

### Added
- `acton test` testing has been revamped, now doing multiple test iterations
  - each test will be run for at least 1ms, for many smaller unit tests this
    means the test case run hundreds of times
  - all the internals have been rewritten to handle multiple tests results from
    a test
  - running multiple test iterations gives better performance measurement but
    can also show flakiness in tests
- `acton test list` will list all the test names in a project
- `acton test --name foo --name bar` will filter to only run tests named `foo`
  and `bar` in a project
- AbE: explain testing with `acton test`
- New methods to interact with environment variables [#1723]
  - `getenv` & `getenvb` to read an environment variable
  - `setenv` & `setenvb` to set an environment variable
  - `unsetenv` & `unsetenvb` to set an environment variable
  - The first set of functions work with strings and attempt to automatically
    detect the encoding, although utf-8 is the only supported encoding by Acton
    right now.
  - The functions ending with `b` work with bytes data which can be used for
    explicit control over encoding.
- `env.stdin_install` now supports both `str` and `bytes` [#1723]
  - It was orignally built to work with `str` which meant it decoded data from
    stdin automatically. This assumed utf-8 encoding.
  - `env.stdin_install` was then changed so the callback would get `bytes`,
    which is technically more correct (it could just be bytes!) but leaves it to
    the application programmer to decode data.
  - A new interface now offers the best of both worlds:
    - `env.stdin_install(on_stdin, encoding, on_stdin_bytes)`
    - by specifying `env.stdin_install(on_stdin=my_cb)`, `my_cb` will be called
      and get `str` input. The encoding is detected by reading the `LANG`
      environment variable or defaults to `utf-8`. It is possible to explicitly
      specify the encoding with the `encoding` argument.
    - Use `env.stdin_install(on_stdin_bytes=my_cb)` to instead receive bytes
- Acton now always compiles everything from source
  - Previously, pre-compiled binary libraries were shipped for the native
    target, so on x86_64-linux, there was a libActon.a compiled for x86_64-linux
  - Now we just ship the source code of Acton base etc and perform the full C
    compilation when we actually run actonc
  - The first invokations of `acton build` is slow, taking up to a few minutes,
    but as all results are cached, subsequent invokations run in fractions of a
    second.
  - `~/.cache/acton` is used to store the cache and it is wiped if it reaches
    5GB after which it will be automatically re-populated when the next `acton
    build` is called
- Low level compiler support for dependencies
  - Place Acton project dependencies in the `deps/` folder and the compiler will
    automatically find them to allow inclusion of Acton modules from other Acton
    projects
  - This implements the low level internal support for finding modules in other
    projects and correctly linking together the final output
  - There is NO support for managing the dependency download itself or even
    compiling the dependency
- `SIGABRT` is now automatically handled by the crash handler for automatic
  backtrace printing or interactive debugging, just like we already manage
  `SIGILL` and `SIGSEGV`
  - This simplifies debugging of Acton itself after catastrophic crashes
- `file` module now has methods to interact with file system, like listing
  files, making directories, stating files, removing files and walking directory
  trees.
- `file.FS.exepath()` returns the path to the current executable
- `acton` now finds `actonc` by looking at its own location rather than assuming
  `actonc` is on the path
- Add `--only-act` to only perform Acton compilation and skip C compilation

### Changed
- `acton test` will compile test functions in dev mode to get asserts
- The `dev` and `rel` folders have been removed, e.g. `out/rel/bin` -> `out/bin`
- Printing of compiler pass debug output from individual files, like `acton
  src/foo.act --types` will now only print output from the specified name and
  not dependencies
  - Previously, dependent modules, like if `src/foo.act` imports `bar`, we would
    also print the types debug output for the `bar` module
  - Printing of compiler pass debug output requires recompiling the module and
    thus shortcutting the up-to-date check. By not printing output for included
    modules, the included modules do not need to be recompiled thus speeding up
    the whole compilation.
- Always link in libprotobuf-c to allow modules to use protobuf tech
- Improved argparse parsing by doing a descent first parsing of options and into
  sub-commands with positional argument parsing happening as a second pass
  [#1714]

### Fixed
- `acton new foo` now creates a new project `foo`
- Fixed handling of failing tests in `acton test` [#1709]
- Fixed required since self is now parsed as a kwd param [#1715]
- Upgrade GC
  - Now ignoring `free()`. This was also previously the case but this was lost
    when we upstreamed the new build.zig for bdwgc. It is now back, which is
    required for handling the "edge", like where syscall / libc calls do malloc
    and then free. uv_fs_scandir is an example of such, which was recently added
    and triggered a bug.
  - Incremental collection has been fixed on Linux so that it should work,
    although it is not supported by the Acton RTS. Incremental collection is
    likely much slower for most programs but with better responsiveness. It
    could potentially be better for very large heaps as well as overhead of
    virtual dirty bit now only hits from a very small heap. It remains to be
    seen.
- `testing.test_runner` has been fixed with regards to scheduling, now we
  actually wait for a test kind to be completed before proceeding to the next.
  Previously for async tests we would spawn all tests immediately and then
  proceed to next test category, so we would oversubscribe the tests runners
  giving worse performance.
- Various fixes to test output, like count of tess was wrong
- numpy now compiles and runs. There are new tests cases!

### Testing / CI
- Tests, like of builtins etc, now run with `--dev` so we get assertions


## [0.20.1] (2024-02-22)

### Fixed
- Install `acton` frontend in Debian package

## [0.20.0] (2024-02-22)

### Added
- New `acton` CLI which takes over as the main acton program, it should be
  called instead of `actonc`, for example `acton build` [#1645]
  - it calls into `actonc` for doing most of the work and is currently mostly
    just a thin wrapper
  - over time, more functionality will be placed in the `acton` frontend
- New `acton test` command which build and runs all test in a project [#1645]
- The compiler now does automatic test discovery
  - Simply doing `import testing` and functions with a name starting with
    `_test` will be identified as a test and run by `acton test`. The functions
    are sorted into categories based on their type signature.
- Run-time reconfigurable `malloc`
  - It is now possible to reconfigure which malloc to use during runtime
  - All external libraries (libuv for example) are now configured to use a
    particular malloc
  - Libraries that did not support a custom alloc have now been extended with
    support for custom malloc.
- Module constants are placed in non-GC heap
  - Using the reconfigurable malloc, we now make use of the "real" malloc (the
    one libc provides) during startup of RTS and up past module init. This means
    all module constants will be placed on the normal heap and not the GC heap.
  - The GC is mark & sweep which means it slows down considerably when there is
    a large live heap.
  - This makes is a viable option to place large amounts of data as module
    constants instead of run time state to speed up programs.
- Fixed size integers arithmetic and comparisons are now unboxed
  - For math heavy programs, this can produce a 4x improvement
  - A lot of witnesses are now unnecessary and thus removed, reducing GC pressure
- `testing` module has gotten a face lift with much better asserts
  - The assert exceptions now include and print the values
  - Formatting happens in `__str__` so performance of exceptions is unchanged
- New `snappy` module in stdlib [#1655]
  - Snappy is a fast compression library
  - Snappy is written in C++ which implied some changes to build.zig and actonc
- It is now possible to print a .ty file by doing: `acton foo.ty`
- Improved size & performance of dictionaries
  - An empty dictionary is now completely empty
  - For low number of elements, the dictionary is actually a list with linear
    searching
  - For 5 elements and up, the dict starts to use a hashtable
- `KeyError` & `IndexError` now include key  / index so it's easier to
  understand what went wrong

### Changed
- The Debian package of Acton now depends on libc 2.27 [#1645]
  - Previously depended on the glibc installed on the the build machine (2.36)
    since it was expanded from `${shlibs:Depends}`
- Now using Zig 0.12.0-dev.2236
  - the build system has changed somewhat so all build.zig files are updated
- DB backend is now optional, include with `acton build --db`
- Using newer version of tlsuv library
- RTS main thread now runs special actors, currently just `Env`
  - This enables us to install signal handlers from `Env` since this must be
    done from a programs main thread.

### Fixed
- `dict` changed internally to allow storing of `None`
- Support `None` in JSON
  - Based on the improved support of dicts
- `lstrip`, `rstrip` & `setdefault` now work properly
- Fix effect of `json.encode()` and `json.decode()` [#1654]
  - They are pure!
- Fix `testing.test_runner` when there are 0 tests to run [#]
- Add tests of client & server in `http` module
- `argparse` module now supports nested command parsing
- `argparse` module now supports `--` for literal interpretation of positional
  arguments
- Fix compilation of projects that used TLS
  - We had missed linking in all necessary mbedtls libraries


## [0.19.2] (2024-01-15)

### Added
- `argparse` now supports optional positional arguments
  - like so: `p.add_arg("foo", "Foo thing", required=False, nargs="?")`
- `print()` now takes multiple new input arguments:
  - `print(*vals, sep=" ", end="", stderr=False, flush=False)`
  - `sep` is the separation character between values, default " "
  - `end` is the line ending character, default "\n"
  - Output is written to stdout per default, set `stderr=True` to write to
    stderr instead
  - set `flush=True` to flush the output
- new `--rts-bt-debug` flag that launches interactive debugger (`gdb`) on
  SIGSEGV / SIGILL

### Changed
- `print()` now formats to a temporary buffer before printing to reduce
  interleaving multiple outputs
- `printn()` has been removed in preference of using `print(foo, end="")`

### Fixed
- `KeyError` now includes the key as part of the error message
  - e.g. `KeyError: getitem: key not in dictionary, key: foobar`
  - The string formatting of the error message including the key only happens
    when the str representation of the exception is necessary, so it does not
    incur a performance penalty in normal scenarios
  - The key for which the lookup was attempted is stored in the `key` attribute
- Homebrew Formula now somewhat decoupled from Stack version [#1627]
  - Idiomatic Homebrew Formulas use system-ghc, i.e. a GHC version installed by
    Homebrew itself and not from Stack. Since we specify a Stack LTS resolver,
    which is a coupled to a particular version of GHC, there is room for a
    version mismatch.
  - The latest occurrence of which was GHC 9.4.8 in Homebrew vs Stack LTS 21.13
    with GHC 9.4.7. A rather silly small mismatch but that nonetheless breaks
    the Homebrew build. This is particularly annoying because it happens only
    after we've made a release, so the feedback is too late and thus a
    correction version must be released to fix the version mismatch (we've
    upgraded to LTS 21.25 with GHC 9.4.8 to align on Homebrew).
  - Now `skip-ghc-check` is used to skip the GHC version check to allow some
    minor mismatch to happen. We must still ensure that at least the major
    version of GHC is aligned, like GHC 9.4.
    
    
## [0.19.1] (2024-01-08)

### Fixed
- Upgraded Stack to 21.25 / GHC 9.4.8
  - This should hopefully fix the Homebrew build


## [0.19.0] (2024-01-08)

### Added
- Much improved argument "rows" support [#1609] [#1617], including:
  - positional & keywords arguments
  - default argument values
- `up`, `down`, `left` & `right` in `term` module now accept `n` arg [#1619]
  - can move multiple steps in given direction

### Changed
- for `http.Client` the following positional arguments are now keyword args:
  - `schema`: defaults to `https`
  - `port`: defaults to `80` for schema `http` and `443` for `https`
  - `tls_verify`: default `True`
  - `connect_timeout`: default `10.0`

### Fixed
- Remove superfluous explicit arguments, now using default values [#1615] [#1618]
- Now possible to print `None` [#1609]

### Testing / CI
- Now testing Telemetrify in GitHub Action workflow as part of CI testing
  - Telemetrify is the largest known application written using Acton, so we add
    testing of it to the Acton repo to avoid accidental breakage
  - Telemetrify main branch is already tested with the latest release of Acton
  - now, new changes in acton are also verified against the telemetrify repo
  - we test against the `acton-next` branch in the telemetrify repo
    - this enables us to make breaking changes in the Acton repo, realize the
      break, then write a fix adapting the telemetrify code to the new Acton
      change and push this to the `acton-next` branch after which the PR on the
      Acton repo can be retried


## [0.18.5] (2023-12-12)

### Testing / CI
- Fix build of APT repo


## [0.18.4] (2023-12-12)

### Fixed
- Add constraint forcing type of self parameter [#1598]
- Let solver use upper bound of type variable when reducing protocol constraints
- Remove subclass constraint on isinstance parameters
- Type error message improvements [#1522] [#1589] [#1596]
- Fix `actonc --debug` [#1591]
  - Now also printing zig output
  - `--verbose` has been removed

### Testing / CI
- Stop testing on MacOS 11 [#1600]
  - Homebrew has dropped support for MacOS 11 so the CI job had to build stuff
    from source making it super slow and fragile, thus dropping it.


## [0.18.3] (2023-11-21)

### Added
- `type()` function that provides the type of something as a string [#1587]
  - Can be really useful as development tool to get inferred types or similar
  - It should not be used for metaprogramming or similar
  - This will likely be removed in the future when there is a better way of
    debugging types, like a language server
    
### Fixed
- Only print truly unhandled exception [#1586]
  - "Unhandled" Exceptions are no longer printed in actor methods called by
    another actor that awaits the return value
  - It used to be that when an actor B raised an exception in a method called by
    actor A, presuming no try/except handling at all, an `Unhandled exception`
    message would be printed in both actor A and B.
  - Now we inspect waiting actors and in case there are any, the exception will
    be considered "handled" in the actor method that raised the exception
- Cleanup old cruft from Makefile [#]
- Now using zig v0.12.0-dev.1536
  - Improved CPU feature detection for Apple silicon
  - Some smaller zig build system changes, but it seems to be stabilizing as
    there are now docs!
- Acton now builds on Apple Silicon MacOS [#1582]
  - It used to not understand the CPU features and thus MbedTLS would fail to
    compile
  - With zig v0.12.0, the correct CPU features are recognized
- Fix int rounding [#1577]
- Improve DNS error handling in net.TCPConnection [#1573]
  - Ignore DNS resolution errors if we're already in connected state
  - Given happy eyeball support, we could get a A record and establish a working
    IPv4 connection while IPv6 would give an error and be retried continuously,
    which is completely pointless when IPv4 is already established.
- Type error now separate error from identifier with `:` [#1583]

### Testing / CI
- Now also testing build / test and running on Ubuntu 23.10
- There are now golden tests for the compilers type errors [#1571]


## [0.18.2] (2023-10-31)

A real fix this time to the Debian APT repo.


## [0.18.1] (2023-10-31)

A small fix for Debian builds.

### Fixed
- Align Debian package building on bookworm / 12


## [0.18.0] (2023-10-30)

### Added
- Exceptions now have a `__str__()` method used to print the exception
  - useful for exception types where we want to be able to include dynamic data
  - string formatting of dynamic log messages is expensive, so we don't want to
    incur that cost for exceptions that are thrown but never printed
  - add extra attributes and print them in `__str__()` in your custom exceptions
- Add `testing` module [#1524] [#1552]
  - Supports four categories of tests:
    - unit tests: `proc() -> None`, think pure functions
    - synchronous actor tests, involves actors
    - asynchronous actor tests
    - env tests
- Improvement to type error messages [#1554] [#1556] [#1559]
- Add `term` module
  - a couple of small helpers for doing colored text and similar in terminals
- Add `random.choice()` & `random.choice()` [#1541]
- Add `printn()` is like print but prints without an ending newline
  - also flushes output immediately, useful to print progress style output
  - this is temporary and will be removed once default argument handling is
    properly implemented
- Add `math.pi = 3.141592653589793` [#1539]
- `acton.rts.enable_gc()` & `acton.rts.disable_gc()`
  - there are situations in which it can be useful to turn off the GC, such as
    during certain test scenarios
- `acton.rts.get_mem_usage()` returns memory usage [#]
  - approximate output due to how the GC works
- Add `uri` module [#1560]
  - Features a `parse_http()` function to parse a HTTP URL into its parts

### Changed
- Reverted to global single threaded malloc [#1547]
  - There have been some reports of errors that could potentially be related to
    per-thread malloc or DNS lookups. In caution, the per-thread malloc has been
    disabled and will be brought back in a safe way once we've been able to test
    it much more thoroughly.
- Integer division by zero now results in exception `ZeroDivisionError`
  - for `float`, `inf` is returned [#1530]
    - this is aligned with IEEE & languages like C, Zig, Rust, Swift, Julia
    - Python raises an exception on float divide by zero
- Haskell Stack updated to LTS 21.13 using GHC 9.4 [#1517]
  - Some tests show actonc running ~25% faster
    - Presumably thanks to more optimizations in ghc
  - C++ seemingly pulled in as a dependency for building Acton itself :(
    - Would be nice to use zig c++ but alas, that does not work
- `actonc` now always built statically on Linux
  - Previously it was only built statically in release mode
  - It does emit some errors / warnings around using dlopen but those are
    harmless and can be ignored in our case
- commands in `argparse` now expect `proc()` rather than `pure()`
- JSON encode/decode are now free functions [#1536]
  - the JSON encode and decode functions were implemented as methods on an actor
    due to an earlier actonc bug
  - bug is fixed, so `encode()` and `decode()` are now moved to free functions
    in the `json` module
  - the old `Json` actor remains and simply wraps the free functions

### Fixed
- Fix error handling in `net.TCPConnection` for single family use [#1546]
  - original error handling presumed a dual stack socket and so would wait for
    both IPv4 and IPv6 to report an error before propagating the error to the
    caller
  - now if only a single address family is used, errors are immediately sent to
    the caller
- Fix error handling in `net.TCPConnection` for dual stack use [#1527]
  - while the original design focused on this use case, there was a bug
- Honor `--root`
  - the automatic detection of root actors based on the name `main` would
    previously override a manually provided one
- Fix time difference calculation when underflowing
- Fix add / sub duration & comparison for `time.Instant` [#1545]
- Fix premature conversion of input to close converter [#1553]

### Testing / CI
- Now building .debs on Debian 12 / bookworm
- Avoid DNS lookups in test [#1551]
  - We have a likely bug around DNS lookups that hits on MacOS. Work around by
    using "127.0.0.1" rather than "localhost" in tests.


## [0.17.0] (2023-09-25)

Acton now has exceptions, how exceptional!

### Added
- Add support for exceptions! [#1463]
  - The syntactic support for exceptions has existed for a long time but the
    underlying run time support was not implemented. It now is!
    - It used to be that exceptions would exit the whole application without any
      means of catching an exception.
  - Unhandled exceptions are now printed to stderr [#1481]
    - Do note however that unhandled exceptions will not exit the program nor
      even the actors encountering an exception. It will abort the execution of
      the current method and nothing else.
- New `http` module [#1485]
  - `http.Client` is a HTTP client that supports unencrypted HTTP on port 80 and
    HTTPS using TLS on port 443
  - `http.Listener` / `http.Server` is a HTTP server component that currently
    only supports unencrypted HTTP (due to lack of a `net.TLSListener`)
  - Supports chunked transfer-encoding [#1510]
- New `logging` module [#1483]
  - Provides logging functionality in an actor centric world
- New `argparse` module [#1499]
  - Command line argument parsing!
- `net.TCPConnection`: A new TCP client connection actor [#1398]
  - Support DNS lookups so the input address can be a name rather than an IP
    address
    - It is still possible to connect using an IP address
  - Supports Happy Eyeballs (RFC6555) which uses both IPv4 and IPv6
    simultaneously to connect using the fastest transport
    - Happy Eyeballs is only used for hostnames. If an IP address is provided,
      we connect directly to it.
- `net.TLSConnection`: A new TLS client connection actor [#1470]
  - A simple TLS client connection actor. It supports disabling TLS certificate
    verification for testing purposes.
  - Using the MbedTLS library and tlsuv under the hood.
- `net.is_ipv4(address: str) -> bool` tells you if something is an IPv4 address
- `net.is_ipv6(address: str) -> bool` tells you if something is an IPv6 address
- AbE: Documented capability based security [#1267]
- The class name of exception errors is now printed on exception [#1423]
- `actonc build --cpedantic` now works, it was previously only supported for
  single files [#1438]
- It is now possible to have mutually recursive definitions between function
  defs, classes and actors [#1433] [#1435]
- RTS now uses a per thread malloc implementation [#1456]
  - `malloc` is part of libgc which has two flavours, a global malloc with a
    lock and a per thread allocator
  - During the restructuring to use Zigs build system, the compilation option to
    use the per thread allocator was lost. It is now back!
  - For parallel workloads across multiple RTS worker threads, there is a clear
    bottleneck around malloc... not very surprisingly ;)
- RTS readyQ and per actor message queue has been optimized [#1456]
  - There is now a tail pointer which significantly speeds up insertions
  - The fields have been slightly reorganized to allow the most important fields
    early so it can be fetched in one cacheline
  - Before, having many concurrent actors with many outstanding messages would
    scale poorly, on an AMD 5950X running the pairs benchmark:
    - before:
      -    1 actor pair & 1   token: ~4M continuations per second
      -   10 actor pair & 1   token: ~650K continuations per second
      - 1000 actor pair & 1   token: ~280K continuations per second
      - 1000 actor pair & 500 token: ~280K continuations per second
    - after readyQ tail optimization:
      -    1 actor pair & 1   token: ~3.8M continuations per second
      - 1000 actor pair & 1   token: ~3.6M continuations per second
      - 1000 actor pair & 500 token: ~700K continuations per second
    - after msg queue tail optimization:
      -    1 actor pair & 1   token: ~3.8M continuations per second
      - 1000 actor pair & 1   token: ~3.6M continuations per second
      - 1000 actor pair & 500 token: ~3.6M continuations per second
  - This is an artificial benchmark where there is extremely little real work
    done, so continuation switching becomes the dominant load. Thus, the
    bottleneck becomes the global readyQ. Using more than 1 worker thread only
    leads to lock contention and so the benchmarks are for 1 worker thread.
    - Since the actor message queue is per actor, it is possible that multiple
      worker threads could work faster but in practice they step on each others
      toes enough around the global readyQ that it is slower overall.

### Changed
- `net.TCPIPConnection` is removed and replaced by `net.TCPConnection`
  - Originally opted to add `net.TCPConnection` now and phase out
    `net.TCPIPConnection` later but as there is already a breaking change with
    the change of Auth -> Cap so all user code related to networking (and other
    things) need to be changed, we might as well change from
    `net.TCPIPConnection` to `net.TCPConnection`
- `DNS` actor is replaced with lookup functions [#1406]
  - The `DNS` actor is removed, the `lookup_a` & `lookup_aaaa` methods it has
    are now free functions in the `net` module, i.e. simply call `net.lookup_a`
  - It was originally an actonc shortcoming that lead to the design with a `DNS`
    actor - it was intentional, so this is more of a cleanup
- Renamed authentication concept to "capabilities" [#1402] [#1407]
  - In order to better reflect the mental model and intuition we want to instill
    in users of Acton, Auth objects are renamed to Cap
    - With a reference to a capability, we can use that capability. This aligns
      with the existing security model for the internal actor domain where an
      actor must hold a reference to another actor in order to call its method.
    - We want to extend that mental model for all external things in the world
      as well.
  - All `*Auth` objects now have a `Cap` suffix
  - All `auth` args are renamed to `cap`
- `SysCap` is a new capability for functions related to Acton RTS System
  internals [#1388]
  - `SysCap` is available from `env.syscap`
  - `SysCap` is separate from the normal capability hierarchy where `WorldCap`
    is the root
    - This is to promote the aspiration to restrict access to RTS internal
    - While `WorldCap` shouldn't be passed around frivolously either,
      capabilities should restricted and delegated, it is still fairly normal to
      pass `WorldCap` while the vast majority of programs should not even need
      `SysCap`
- The `msg` of exceptions is now optional [#1422]

### Fixed
- Fix control flow bug for `continue` in `for` loop [#1265]
- Fix control flow bug for `return` in `while loop` [#1194]
- Fix comparison of optional types [#1186] [#1506]
- Fix necessary casts for bool checks on tuple field [#1500] [#1504]
- Throw exceptions for unimplemented builtins [#1010]
  - Previously printed to stderr and did `exit(1)`
  - Now throws a `NotImplemetedError` instead!
- Failed dict key lookups now throw `KeyError` [#1499]
  - Previously incorrectly raised `IndexError`
- Document use of `--sigs` in Acton-by-Example [#1405]
- Fix up-to-date check for stub compilation [#1399]
- Improve support for alternate output in actonc [#1395]
  - When alternate output is enabled, like `actonc --types`, now uses quiet
    mode, thus suppressing various progress messages which interferred with the
    alternate output
  - Avoid errors when compiling files without a root actor
- Clean up old generated output files [#1411]
  - When the source files is moved or removed, also remove the corresponding
    output files
- Fix return value of int hashable [#1415]
- Fix module import check [#1420]
- Avoid segfault when exception `error_message` is not set [#1422]
- Bump Zig version to v0.11.0 [#1421]
- Fix `reversed([])` which would `SIGILL` in dev mode [#1455]
- Fix `reversed([1,2,3])` which now returns reversed result [#1455]
  - Previous code did the reversal but returned the original value :P
- Fix `i64` comparisons like eq/ne/etc [#1459]
  - Would just return the wrong results, like `i64(0) == i64(0)` would not
    return `True`. Now works as they should!
- Fix list add with empty list input, like `[1]+[]` [#1461]
  - Used to segfault, now works as intended

### Testing / CI
- Stop testing on Ubuntu 22.10 since it is End of Support


## [0.16.0] (2023-07-03)

Primarily addition of simplified TCP reconnection, related fixes and functionality.

### Added
- Add `.close()` and `.reconnect()` on TCP client actor [#1383]
  - It is now possible to explicitly close or reconnect a TCP client
- Add RTS Monitor actor in `acton.rts.Monitor()` [#1383]
  - The RTS Monitor actor starts a worker monitor per worker thread, each pinned
    to a particular worker thread. By doing so, it can retrieve information from
    each worker thread in safe manner, honoring the RTS design.
  - Currently just supporting getting handles from I/O subsystem.
- Add `env.nr_threads` [#1383]
- Add `set_actor_affinity(wthread_id)` [#1383]

### Changed
- Include DNS query hostname in `on_error` cb [#1382]
  - Simplifies retrying a query since we otherwise do not have a persistent
    tracking object per query

### Fixed
- Fix `--rts-debug` [#1383]
  - Has been broken since new builder but is now fixed
- Fix off-by-one in worker thread wake up [#1383]
  - Waking all threads would not consider all threads as there was an off-by-one
    error.
  - No known problems in the field from this, it was only noticed in development
    using --rts-wthreads=1
    - The RTS uses at least 4 workers per default
- Use relative source file path in logs [#1383] [#1391]
  - `__FILE__`, set by the C compiler, is used to include source file path in
    log messages
  - Zig uses absolute paths to all files
  - now using `-ffile-prefix-map` to make path relative
  - project dir name also included, for example `base/rts/rts.c`, to make it
    easier to understand from which project a file comes from
- Assignment in multiple branches [#1390] [#1392]
  - Only assigning in multiple branches (not before branches) would lead to
    redefining shadowing variable of outer scope in low level generated C code
  - Info guiding joined assignment has been fixed

### Testing / CI
- Verify we cannot instantiate WorldAuth


## [0.15.3] (2023-06-27)

### Added
- `actonc --cache CACHEDIR` can be used to specify the build cache directory

### Fixed
- static compilation with Musl libc is now possible on Linux [#1372]
  - adjusted to adjtimex
- hashing for `int` now supports values outside of `i64` [#1348] [#1367]
- fix `__pow__` to avoid compiler optimization bug [#1371]
- bump Zig version [#1374]
  - avoids "File not Found" error
- text color in SVG in docs now follow font color [#1365]
- fix hooking of thread creation to inject signal handler wrapper for stop the
  world [#812]
- corrected arguments passed to `on_error` callback of `net.DNS` related lookup
  functions [#812]
  - .act file specified 2 arguments to the `on_error` callback while the .ext.c
    file only sent a single argument

### Testing / CI
- cross-compilation is now tested in CI in all jobs for these targets:
  - `aarch64-macos-none`
  - `x86_64-macos-none`
  - `x86_64-linux-gnu.2.27`
  - `x86_64-linux-musl`
- CI uses `--cache` to place build cache in `~/.cache/acton/test-build-cache`,
  which is in turn cached in CI
  - the cross-compilation testing meant testing went from ~1 minute to ~3, with
    caching it remains at around ~1 minute


## [0.15.2] (2023-06-16)

Elevate Acton's build capabilities by completing the adoption of the Zig build
system. Everything, including external library dependencies, builtins, RTS,
stdlib and backend, is now built using build.zig files. A hierarchy of zig
modules are formed, which allow building the entirety of the Acton system with a
single zig build, which is what actonc calls internally. This enables complete
control over all aspects of the low level compilation.

The most striking feature unlocked is likely cross-compilation:

  $ actonc --quiet helloworld.act 
  $ file helloworld
  helloworld: ELF 64-bit LSB executable, x86-64, version 1 (SYSV), dynamically linked, interpreter /lib64/ld-linux-x86-64.so.2, for GNU/Linux 2.0.0, with debug_info, not stripped
  $ actonc --quiet helloworld.act --target x86_64-macos-none
  $ file helloworld
  helloworld: Mach-O 64-bit x86_64 executable, flags:<NOUNDEFS|DYLDLINK|TWOLEVEL|PIE>

Libraries for the local platform are still prebuilt and included in the Acton
distribution, hich are used when using the default target, i.e. targetting the
local machine. For any customization to the target, everything will be built
from source.

### Fixed
- revamped low level build, now potentially rebuilding entire Acton system from
  source code
  - allows cross-compilation and similar advanced features
  - use `--target` for cross-compilation, e.g. `--target aarch64-macos-none` to
    target an Apple M1 computer
  - for Acton projects, there is now a `build-cache` directory that caches all
    built output and speeds things up tremendously
- `json` module now correctly encodes and decodes floats [#1345] [#1349]
- zig build of all external library dependencies
  - gives us much better control over how libraries are compiled
  - much much faster! autoconfig is really slow!
    - e.g. building protobuf-c takes a few seconds on a 2015 MBP while with
      autoconf, it spends > 1 minute trying to figure out capabilities of the
      C++ compiler, despite the C++ parts of libprotobuf-c not being enabled!
    - the debian test job now often build Acton in less than 3 minutes, macos-13
      often run in ~4 minutes - a real improvement!
  - libargp [#1336]
  - libbsdnt [#1337]
  - libgc [#1344]
  - libnetstring [#1325]
  - libpcre2 [#1331]
  - libprotobuf-c [#1341]
  - libutf8proc [#1332]
  - libuuid [#1340]
  - libuv [#1334]
  - libxml2 [#1333]
  - libyyjson [#1323]
  - remove libbsd & libmd as dependency [#1329]
    - only use was of arc4random in numpy, which is now rand using()
- backend is now built using zig [#1346]
- use curl instead of git clone to fetch dependencies [#1343]
  - much faster and reduced disk usage

### Testing / CI
- caching has been vastly improved in CI
  - based on the new zig build system, we utilize zigs excellent caching
    capability by using a single zig cache for the entire build of Acton. In CI,
    we cache the zig-cache directory, so we don't actually have to recompile
    files at all. Some CI runs now take less than 2 minutes to build Acton!
  - we should be able to  trust Zigs caching to do the right thing, if files are
    modified it will notice!
- testing of the Homebrew Formula has been removed [#1338]
  - since some time, this test job has been intermittently failing, or rather
    only intermittently passing as most of the time it fails
  - to avoid lots of errors in CI, the job has been removed
  - the failures are likely coming from some change in brew behavior
  - we use a fairly hacked up and not supported workflow
  - several attempts to fix it have been unsuccessful and we're unable to spend
    more time on it right not
- removed test of compiling Acton on Ubuntu 20.04 due to problems with stack
  - note how executables built by actonc are still compatible with Ubuntu 20.04


## [0.15.1] (2023-06-02)

A better strategy for constraint solver results in vastly lower constraint
solving times and thus reduced overall compilation times. Large improvements in
code generation resulting in less memory allocations and thus a much lower load
on the GC, yielding much better runtime performance.

The internal compilation of generation C code has been revamped, now more
structured and simplified in many ways, internally making use of the Zig build
system which in turn unleashes a lot of benefits.

### Changed
- release builds now use `-O3` and dev builds use `-Og` [#1270]
- Collection overloading has been removed [#1316]
  - It was previously possible to overload collections like dict / Mapping
  - {} now always means the builtin dict

### Fixed
- Faster constraint solver through new strategy [#1316]
  - Evaluates vastly fewer possibilities
  - One application used to take over 10 mins for constraint solving which now
    runs in roughly 10 seconds - woohoo
- New second stage compilation of generated C code [#1249] [#1304]
  - new `builder` performs "second stage" compilation of the C code that
    `actonc` generates into object files, archives and executable binaries
  - Built on Zig's Build System, gaining all that it offers
  - Very good caching, dependency detection, up-to-date checking and concurrency
  - Custom compilation to make `builder` itself portable
  - Compilation can now be more clearly separated in two steps:
    - step 1: `actonc` compiles `.act` to `.c` & `.h`
    - step 2: `builder` compiles `.c` & `.h` to `.o` & `.a` & executables
  - Up-to-date checking in actonc adjusted to only compare `.act` with `.c` &
    `.h` output
  - `builder` does a fantastic job of following dependencies (looking at
    `#include` statements etc) to figure out when things need to be recompiled
  - All of this is internal, `actonc` calls `builder` under the hood, much like
    it earlier called `cc` under the hood
  - `--no-zigbuild` can be used to force old compilation method
    - `--no-zigbuild` will be removed in the future
- Much faster build of Acton itself using prebuilt libActonDeps [#1279] [#1282]
  - Uses a checksum of git refs of all lib that constitutes libActonDeps
    - If any dep lib is updated to use new version, libActonDeps will be rebuilt
  - Uploaded to github.com/actonlang/libactondeps and downloaded on demand from
    normal Makefile, thus used for local builds and in CI
  - Falls back to local compilation if prebuilt version is not available
- builtins, RTS & stlib now organized as an Acton project called `base` [#1309]
  - More streamlined towards imagined design of how project dependencies will
    work in the future, meaning less special kludges
  - Cleans up include paths and similar, avoiding potential naming conflicts
- builtin code is now generated [#1256] [#1260]
  - `__builtin__.c` and `__builtin__.h` are now generated from `__builtin__.ty`
    at build time, whereas they were earlier checked in to git, having once been
    generated but heavily modified by hand
  - given complexity of these files, it is difficult to keep the files up to
    date when there are changes to the `CodeGen` pass in `actonc`
  - `actonc` CodeGen pass is now infused with some of the bespoke customizations
    done for builtins, other customizations have been removed to streamline the
    whole thing or inserted into .ext.c file to use the "standard way of
    customization" (what an oxymoron)
- Better performance through code generation improvements [#1263] [#1274]
  - Code generation has been improved, primarily to avoid unnecessary
    allocations, thus reducing pressure on GC, leading to improved performance
  - One application that ran in > 12 minutes now run in < 2 minutes
- `xml` module now correctly parses default namespace [#1262]
- address `xml` bugs with more null checks [#126]
- Switched to a nightly version of zig [#1264]
  - pre-release version of zig v0.11
  - we still pin to this particular zig version which goes through the Acton CI
    testing so there is relatively low risk of this silently breaking something
- Document `after` and encourage not using `sleep` [#1269]
- `actonc` now transparently passes through zig output [#1277]
  - treats subprocess output as bytestring instead of trying to decode it
  - we only pass it through anyway, there is no analysis done on it
  - avoids errors seen when not using UTF-8 locale, like when `LANG` is unset
    (effectively defaulting to `C`)
- Remove bunch of old code, irrelevant tests, old gen env scripts ect [#1278]
- `math` module switched from stub style to .ext.c style [#1309]
- Add missing MacOS headers [#1309]
- Remove note on segfault in AbE that's no longer valid [#1303]

### Testing / CI
- Added macos-13 as test target in CI [#1258]
- New CI job to build libactondeps and upload to "cache" repository [#1283] [#1284]
  - Also using cached for CI builds (as well as local)
  - MacOS CI builds 12 -> 6 minutes, Linux ~8 -> 4 minutes
    - brew-macos is still slow, but we get quicker feedback of failures looking
      at test-macos & test-linux jobs
- Fixed Homebrew build by applying workaround
  - Broke due to upstream changes and is still broken with default suggested
    config in `brew new-tap`


## [0.15.0] (2023-04-26)

### Added
- `actonc` is now statically linked in the Acton APT repo packages [#1148]
  - enables development using Acton on Ubuntu 18.04, Debian 10 and distributions
    of similar age
  - static linking only works when the build platform is a slightly older Linux,
    it works on Debian 11 which we are using, while on a newer Debian (testing
    as of December 2022) the compilation fails
  - our static compilation is conditioned on `STATIC_ACTONC=true`, which is set
    in our `build-debs` CI job which builds the .deb packages used in the Acton
    APT repo
  - local compilation still defaults to a dynamically linked `actonc`
- Parallel GC marking, speeding up mark phase significantly on computers with
  many cores [#]
  - Up to 16 parallel threads are used for marking
- Add `sorted()` function [#1211]
  - Uses timsort, which is the same sorting algorithm used by Python and Java's
    Arrays.sort()
- Add `re` module for regular expression matching [#1208]
  - Offers `match()` function to match on text,
    - Unanchored pattern matching, unlike the Python equivalent which is
      anchored at the start per default (seems highly unintuitive)
- Completely revamped `time` module [#1188]
  - The high level interface is now oriented based on the two common usage
    patterns of measuring elapsed time or telling the current date and time.
  - `Stopwatch` measure elapsed time
  - `time.now()` now returns a DateTime object, which is a higher level object
- New fixed width integers: i16, i32, i64, u16, u32, u64 [#1202] [#1202] [#1203]
- Backend queue subscriptions now done in bulk [#1127]
  - An actor mailbox is mapped to a queue in the backend
  - For every actor creation, the RTS would create and subscribe to the
    corresponding queue.
  - There's a new interface for queue subscriptions where individual queues are
    grouped together into queue groups, so the RTS only needs to subscribe to a
    group once
- New acton projects are now git initialized [#1185]
  - Using `actonc new foo` to create a new Acton project, we now check if git is
    available and if so, initialize the repository. Also include a `.gitignore`
- Allow overriding number of worker threads [#1199]
  - It's been possible to set but we always used a minimum of 4, so even setting
    threads to 2 you would end up with 4. It can be really useful for debugging
    to run on a single WT, so honoring this is useful.
- Add list methods `clear`, `extend` & `pop` [#1206]
- New `--rts-no-bt` option to disable automatic backtrace printing [#1226]
  - Automatic backtrace printing is nice for the normal case where one might run
    a program and do not have core dumps enabled
  - However, when doing actual debugging, one usually enables core dumps and
    analysis it using a debugger interactively, in which case it's only annoying
    to get a couple of screenfuls of backtrace in the terminal on every
    iteration
- Laid foundation for exception handling [#1228]
  - Handles exceptions for CPS converted code
  - Proc style functions do not currently handle exceptions properly
  - Not fully enabled just yet, as it requires some more work
- `int` literals between 0 and 256 are now statically allocated [#1235]
  - Python uses the same trick for -5 to 255 for speedup for commonly used
    integers
  - Acton literal negative integers are really not negative integers but an
    expression of "minus" and the integer 5 so we cannot currently do the same
    trick for common negative values, like -1 etc
- lists can now shrink to reduce memory usage [#1237]
  - When list length goes below half, the list will be reallocated and copied
    over to a new memory area

### Changed
- bash completion for `actonc` now completes `.act` files [#1246]
- `TCPIPListener` interface has changed for callback registration [#1181]
  - The `on_receive` and `on_error` handler for individual client connections
    (`TCPListenConnection`) are now registered after instantiation of each
    `TCPListenConnection` actor by calling `cb_install()`.
    - This is most appropriately done in the on_accept callback.
  - Unlike the old pattern, where we provided these callbacks up front to the
    `TCPIPListener` actor, having them registered per client connection
    naturally opens up to having different handlers per client.

### Fixed
- Fix `@property` handling & inference [#1207]
- Fix bug in dict `__eq__`, so equality check now works [#1144]
- `min()` & `max()` now work as they should [#1150]
- `isinstance` now works correctly [#1124]
- Fix compilation with return in nested branches [#1162]
- Signal interrupts are now properly handled in acton.rts.sleep() [#1172]
  - Previously, a signal would interrupt the sleep and it would simply not sleep
    long enough. Now, if interrupted, the sleep is called with the remaining
    time until the full duration has passed.
- Fix worker thread indexes in WTS rtsmon interface [#1176]
- `bool([])` now correctly returns False [#1193]
- Correct `hex`, `bin` and `ascii` functions [#1196]
- `actonc docs --signs` now works [#1197]
- Correct pid is now reported in rtsmon [#1177]
- Atomic mallocs are now used where possible to speed up GC [#1225]
  - The GC does not need to scan the value of a `str` or `bytearray`, so they
    are now atomically allocated which means the GC will skip scanning them
- Document more list operations [#1136]
- Explain named tuples [#1192]
- Improved some parser errors [#1198]
- Now using zig v0.10.1 [#1174]
- Update to LTS 18.28 [#1141]
- Internal name mangling has been changed [#1160]
- builtins has been reorganized [#1169]
- New `make clean-all` target to clean move stuff [#1210]

### Testing / CI
- Add Ubuntu 18.04 as test platform in CI [#1149]
  - It's not possible to build Acton on Ubuntu 18.04
  - As actonc is now statically built, the version built on Debian now also runs
    on Ubuntu 18.04!
- Test all available operations on lists [#1137]
- Test all available operations on dicts [#1140]
- Concurrent builds disabled on MacOS due to intermittent failures [#1145]
- web page rebuild now triggered on changes to docs/acton-by-example [#1216]
- Deb package now also gets a deterministic name [#1217] [#1219] [#1220]
  - Makes it much easier to install the pre-built tip packages for testing / CI
    etc on other repos


## [0.14.2] (2022-11-27)

### Fixed
- Improve `actonc` performance [#1119]
  - The constraint solver can have a massive performance impact on the
    compilation process, in particular if it has a very large amount of
    solutions to evaluate.
  - The number of alternative solutions had too little weight during constraint
    sorting which would result in a very large amount of potential solutions to
    evaluate. An example program took 31 minutes to compile, which after the fix
    compiles in milliseconds.
  - For a 100 constraints, with the wrong strategy we might need to evaluate
    5^100 solutions (heat death of universe etc) whereas if we do things
    correctly we can solve all constraints in perhaps 100*3 tries. Exponential
    is exponential.
- Fixed size `i64` integer type is now instantiable [#1118]
- Improved str to int conversion [#1115]
- Corrected str `.split` and `.splitlines()`
- Correct DB server & client comm loop select handling [#1111]
  - Ignores EBADF and have ensured this design is correct with regards to timing
    of invalid fds.
- Drop explicit `gcc` dependency for Debian package [#1110]
  - Haskell GHC still depends on it though, so it still gets installed.
- Use slightly newer bsdgc / libgc version [#1112]
  - Slight build simplification as we've upstreamed some modifications.


## [0.14.1] (2022-11-14)

### Added
- `actonc --cc` to specify which C compiler to use to compile a module and
  binary executables [#1103]
  - Note that the Acton system is still compiled by `zig cc`. On Linux we are
    targeting GNU libc 2.28, which might affect compilation of individual
    modules or executables.

### Fixed
- `float.__ge__` is now working correctly [#1105]
- Removed incremental operations from integers [#1106]
- Improved `int` to `str` conversion [#1107]


## [0.14.0] (2022-11-10)
Acton RTS now does garbage collection!

### Added
- The Acton RTS now does garbage collection [#1091]
  - Using libgc a.k.a the Boehm-Demers-Weiser garbage collector
  - The GC stops the world to perform garbage collection during which all Acton
    RTS worker threads are paused. It is likely this will be visible as pauses
    of the whole system.
  - Performance appears to be largely on par with and without GC but this is
    based on small artificial programs.
  - It is possible to disable the GC at run time by setting the environment
    variable `export GC_DONT_GC=1` before starting the Acton application
    - This will be removed in the future when the GC has been field proven.
  - Long term is to implement an Acton specific GC that can, for example, avoid
    stop the world events by doing collection per actor. This is quite far into
    the future. Until then, this will have to do!


## [0.13.1] (2022-11-10)

### Changed
- Allow `_` as a dummy variable name [#1020] [#1061]
  - `_` can be used in an assignment to effectively throw away a result
  - Unlike using a variable like `dummy`, `_` acts as a wildcard from a type
    perspective, so that we can do `_ = 3` and `_ = "a"`, while if we attempt to
    use another dummy variable name we will get a type error as we try to assign
    it values with different types
- `__self__` has been renamed to `self` [#1056]
  - it is a reference to the own actor and holds the "external" view, i.e. it
    can be passed to another actor as a reference to the local actor

### Fixed
- Correct DB client comm thread to avoid potential deadlock [#1088]
  - Incorrect handling of error return status from select meant we could attempt
    to read on fds that had no data and thus the comm thread would deadlock.
  - Now we do proper error handling, always continuing for another spin &
    attempt at select in case we get an error back.
  - The (under development) garbage collector (GC) uses signals to instruct
    threads to pause for stop the world events and thus we end up interrupting
    the select loop a lot more frequently than before, thus surfacing this bug.
- Correct DB client comm thread to avoid busy waiting [#1089]
  - On Linux, using `select()` with a timeout, if the select is interrupted the
    timeout value will be modified to reflect the time not slept. Thus the next
    select in our comm thread loop would sleep for a shorter period of time.
    Depending on the timing of the interrupt, the sleep might be shortened to
    effectively form a busy wait.
  - The (under development) garbage collector (GC) uses signals to instruct
    threads to pause for stop the world events and thus we end up interrupting
    the select loop a lot more frequently than before, thus surfacing this bug.
  - Fixed by always resetting the timeout value in the loop.
- Make RTS DB clients stick to one partition [#1087]
  - Make sure RTS (a DB client) does not hop between different DB server
    partitions even if they learn about disjoint gossip views.
  - Prevents incorrect operation when DB servers are not aware of each other but
    are "joined" by a RTS that see all the servers.
  - This scenario is most easily reproduced by starting DB servers without
    specifying a seed, and so the DB servers won't see each other, and then let
    a RTS connect to the DB servers, which then sees a view of all 3 servers.
    - This is now rejected as invalid.
  - Using vector clocks to determine and reject invalid views. Very elegant =)
- Correct `time.monotonic()` [#1097]
  - It returned a wildly incorrect results as the nanoseconds part was not
    properly added up with seconds.
- Include argp-standalone library in libActonDeps [#1058]
  - No more external dependencies!
  - argp is available as part of the system on GNU/Linux but on MacOS we have
    relied on the argp-standalone package installed via brew. We now prefer to
    use our own on both Linux and MacOS.
- Acton system is now compiled with `-Werror` to improve code quality [#1060]
  - There are some exceptions to this but the overall goal is to be essentially
    free of compilation warnings
- Fix bug in truediv for `int` [#1076]
- Fix bad codegen of classname argument to `isinstance()` [#1055]
- Correct effect declaration to `mut` for some builtin protocols [#1053]
- Method decorators like `@staticmethod` now work [#1054]
- Added lost constraints inferred on target expressions [#1050]
- Avoid undefined behavior in builtin object hash [#1065]
- Clean up library include paths etc [#1068] [#1077] [#1080] [#1092]
  - Made possible by including all of our external dependencies in libActonDeps

### Testing / CI
- Add back testing on Ubuntu 20.04 [#1093]
  - libxml2 requires a newer automake (1.16.3) than is available on Ubuntu 20.04
  - We fix this by hacking the configure.ac file to require the version
    available on Ubuntu 20.04 (1.16.1)


## [0.13.0] (2022-11-04)
New "deactorizer", which unlocks proper async / sync actor method calls.

### Added
- Added new "deactorizer" pass in compiler [#374]
  - No real user visible change, like no change in syntax, but we now properly
    compile programs with regards to async / sync calling behavior of methods.
  - Briefly, an actor method called from the local method is called directly.
    This effect is called "proc". Remote actor methods are normally called
    asynchronously and these are called "action". If we assign the return value
    of an action, we are locking for a synchronous behavior which is achieved by
    an await. These semantics are now correctly implemented.
  - In particular, passing methods as arguments, a method might not know whether
    it is passed an action or proc and thus needs to handle this in a generic
    way. This is particularly tricky as we don't want to to any run time
    inspection of arguments and thus need to have it all figured out at compile
    time.
  - Many many many other things are fixed through the merge of the new
    deactorizer. There are improvements and fixes to various passes in the
    compiler. This has been in the works for almost a year.
- Added `--auto-stub` to `actonc` [#1047]
  - Enables automatic detection of stub mode compilation
- Extended actor argument pruning analysis to honour `NotImplemented` [#524]
  - Pruning analysis prunes away arguments that are not used under the lifetime
    of an actor, e.g. an argument only used for actor body initialization code.
    Pruned arguments are not persisted.
  - Pruning analysis does not cover C code, so when one or more methods are
    implemented in C and defined as `NotImplemented` in the Acton module, we
    cannot reliably determine what arguments are used or unused.
  - The safe choice is to assume all arguments are used, which is what we are
    now doing.
  - This removes a bunch of `_force_persistance` methods in stdlib.

### Changed
- Default is now to not automatically detect stub mode [#1047]
  - Use `--auto-stub` to enable automatic stub mode detection

### Fixed
- Now using zig v0.10.0, which was recently released [#1029]
  - Previously using a nightly build of v0.10
- Correct arithmetic operations using hexadecimal literals [#1027]
- Build actondb using zig with -target [#1003]


## [0.12.0] (2022-10-27)
Edvin's second birthday, only 10 minor releases behind Acton ;)

### Added
- Zig is now used as the C compiler for Acton [#972]
  - Many parts of Acton, like the run time system, builtins and parts of the
    standard library are written in C
  - actonc compiles Acton programs into C which are then compiled into binary
    executables using a C compiler
  - zig is now used for both of these use cases
  - zig is bundled with Acton so that we know what version of zig we get, which
    is the same across Linux and MacOS
- Acton programs on Linux are now backwards compatible to GNU libc v2.28
  - Previously, acton programs would be built for the GNU libc version on the
    compiling computer, making it impossible to run on older distributions
  - Now compatible with for example Ubuntu 20.04 LTS & Debian 10
  - This is made possible by zigs incredible cross-compilation functionality,
    which isn't just about targetting other OS, CPUs but also older libc
    versions
  - v2.28 appears to be the oldest version we can practically target without
    code changes, even earlier versions fail compilation
  - We could reduce backwards compatible, for example by targetting glibc 2.31,
    if we find things that we would like access to, i.e. don't regard glibc 2.28
    compatibility as a hard promise
- Added `--always-build` to actonc [#988]
  - Used in test suite so that we always force compilation in order to ensure
    valid test results
- `actonc` argument parsing now done using sub-parsers, allowing greater freedom
  in constructing more complex commands [#976]
- All external library dependencies are combined in one .a archive [#849]
  - Decouples library dependency in builtins, RTS & stdlib from actonc compiler
    arguments
- All external library dependencies are now built from source [#984]
  - Allows us to compile them with zig, thus power to select target libc
- Add `xml` module [#835]
  - Offers simple `encode()` and `decode()` operations
  - Based on libxml2
- The `int` type now supports arbitrary precision [#146]
  - Add some big numbers!
  - The previous implementation of `int` was as a signed 64 bit integer, this is
    now available as the `i64` type in Acton, although its use is currently
    quite limited.
  - Longer term, fixed size integers like `i64` or `u64` (for an unsigned) are
    available and can be chosen for high performance use cases. Developers
    familiar with this level of coding are likely able to make an informed
    choice about what integer type to choose. Using `int` for the arbitrary
    precision type is the safer choice which will make most users happy.
  - Using BSDNT library, which is a reasonably fast C implementation of
    arbitrary precision types and arithmetic operations. It is not as fast as
    MPL but has a more liberal license.

### Fixed
- Fixed seed arg parsing in actondb [#900]
- Avoid crash during TCP client resume
- DB now using logging rather fprintf(stderr, ...)
- Reduce unprovoked CPS & 'rtail' bugs [#949]
- Update docs for --root & `runacton` [#950]
- `file.ReadFile` can now read arbitrarily large files [#955]
- RTS does proper error handling of DB interaction [#957]
  - This is a huge improvement!!!
  - The run time system now properly reads the return code from all DB query
    operations and acts appropriately. For example, lacking a quorum, the RTS
    will continuously retry an operation until quorum can be reached.
  - For some failures a larger chunk of operations needs to be retried, i.e. we
    can't just wrap up a small function in a retry loop but need a larger retry
    loop around a group of operations.
  - DB API now returns a minority status which the RTS can and does react on
    - Typical example is with 3 DB nodes and a commit goes through on 2, i.e.
      with a quorum and is thus considered a success, however the 3rd node
      rejected it because of a schema mismatch. The RTS can now be notified
      through the minority status and attempt to repair the schema.
      - A typical example of schema repairs necessary are for the queues, which
        are dynamic. Every actor gets a queue in the database, so when new
        actors are created, new queues also need to be created and if a
        particular DB server is not up when the queue is created, it will be
        missing and needs to be repaired later on.
      - We should have proper sync up between DB servers, so that they query
        each other and converge on the latest state. Until then, repair
        initiated from RTS is our way of fixing it.
- Notify gossip view to clients (RTS) from agreement round leader [#951]
  - For example, in this scenario:
    - db1 is started
    - RTS is started & connected to db1 but unable to progress due to no quorum
    - db2 is connected, gossips with db1 and we now have quorum
    - RTS continues to be stalled as it is never notified about db2 and thus
      unable to reach a quorum
- Avoid MacOS quarantine shenanigans that kills actonc [#971]
  - MacOS has some quarantine concept, so like if a file is downloaded from the
    Internet, it is marked as quarantine and the user is asked "Are you sure you
    want to run this" after which the quarantine flag, which is stored as a file
    system extended attribute, is cleared.
  - Somehow we trigger this quarantine, presumably by that we overwrite, through
    cp, a binary executable that macos has run and this triggers it to set the
    quarantine flag. The effect is that whenever we execute actonc, MacOS kills
    -9 it, which is obviously rather annoying.
  - By copying to a temporary file and then moving it in place, we avoid MacOS
    setting the quarantine flag. We already did this, though for other reasons,
    for actondb, so in a way this is a unification for the files in bin/

### Testing / CI
- Simplify and clean up RTS DB test orchestrator [#941] [#973]
- Stop testing on Ubuntu 20.04
  - It's not possible to compile libxml2 on a stock Ubuntu 20.04 as a newer
    version of automake is required than is shipped
  - We mainly want to uphold run time compatibility with Ubuntu 20.04, like it
    should be possible to run Acton applications but utilizing Ubuntu 20.04 as a
    development platform for Acton is not a high priority target, thus dropping
    it is quite fine.
- Revamp Increase timeout
- Avoid kill -9 on macos [#969]
  - MacOS quarantine functionality thinks we are doing something fishy and kill
    -9 our process
  - Worked around by doing cp & mv instead of just a cp


## [0.11.7] (2022-10-03)
Many important fixes for RTS/DB and the language in general!

### Added
- Bash completion is now part of the Debian packages & brew formula

### Changed
- actondb now uses a default value for gossip port of RPC port +1 [#913]
  - The gossip protocol only propagates the RPC port & parts of the
    implementation has a hard-coded assumption that the gossip port has a +1
    offset
  - In order to avoid configuration errors, the default gossip port is now RPC
    port + 1 and if another gossip port is explicitly configured, an error log
    message is emitted on startup.
  - While this is marked as a change, it could really be considered a fix as any
    other configuration of the system was invalid anyway.

### Fixed
- Fixed include path for M1 
  - /opt/homebrew/include added to header include path [#892]
  - Actually fixes builds on M1!
  - This has "worked" because the only M2 where Acton was tested also had header
    files in /usr/local/include but on a fresh install it errored out.
- Fix up-to-date check in compiler for imported modules from stdlib [#890]
- Fix seed arg parsing in actondb that lead to "Illegal instruction" error
- Fix nested dicts definitions [#869]
  - Now possible to directly define nested dicts
- Avoid inconsistent view between RTS & DB in certain situations [#788]
  - If an RTS node was stopped & quickly rejoins or if a transient partition
    happens and the gossip round does not complete before the partition heals.
  - We now wait for gossip round to complete.
  - This ensures that local actor placement doesn't fail during such events.
- Fix handling of missed timer events [#907]
  - Circumstances such as suspending the Acton RTS or resuming a system from the
    database could lead to negative timeout, i.e. sleep for less than 0 seconds.
  - The libuv timeout argument is an uint64 and feeding in a negative signed
    integer results in a value like 18446744073709550271, which roughly meant
    sleeping for 584 million years, i.e. effectively blocking the RTS timerQ.
  - It's now fixed by treating negative timeouts as 0, so we immediately wake up
    to handle the event, however late we might be.
- Timer events now wake up WT threads after system resumption [#907]
  - Worker Threads (WT) are created in `NoExist` state and should transition
    into `Idle` once initiated, however that was missing leading to a deadlock.
  - This was masked as in most cases, a WT and will transition into `Working`
    once they've carried out some work and then back into `Idle`
  - `wake_wt` function, which is called to wake up a WT after a timer event is
    triggered, wakes up threads that are currently in `Idle` state, if they are
    in `NoExist`, it will do nothing.
  - If there is no work, such as the case after system resumption from the DB,
    WTs will stay in the `NoExist` state and then `wake_wt` will do nothing, so
    the system is blocked.
  - WT now properly transition into `Idle`.
- Only communicate with live DB nodes from RTS DB client [#910] [#916]
  - When the RTS communicates with the DB nodes, we've broadcast messages to all
    servers we know about. If they are down, they've had their socket fd set to
    0 to signal that the server is down. However, fd=0 is not invalid, it is
    stdin, so we ended up sending data to stdin creating lots of garbage output
    on the terminal.
  - fd -1 is used to signal an invalid fd, which prevents similar mistakes.
  - The DB node status is inspected and messages are only sent to live servers.
- Avoid segfault on resuming TCP listener & TCP listener connection [#922]
  - Invalidate fds on actor resumption [#917]
- Remove remaining ending new lines from RTS log messages [#926]
- Remove ending new lines from DB log messages [#932]

### Testing / CI
- Rewritten RTS / DB tests [#925] [#929]
  - More robust event handling, directly reacting when something happens, for
    example if a DB server segfaults or we see unexpected output we can abort
    the test
  - Now has much better combined output of DB & app output for simple
    correlation during failures
  - Test orchestrator now written in Acton (previously Python), at least async
    IO callback style is better supported to directly react to events...


## [0.11.6] (2022-09-20)

### Fixed
- Homebrew Formula now includes util-linux for Linux
  - required for <uuid/uuid.h>


## [0.11.5] (2022-09-20)

### Fixed
- Homebrew Formula test [#882]
- Homebrew Formula now pins GHC dependency to version 8.10 [#885]
  - This is aligned with the stack resolver version we're currently using
- actondb is now statically linked with protobuf-c [#887]
  - Found in brew linkage testing, which should now pass


## [0.11.4] (2022-09-19)

### Testing / CI
- Minor correction to Homebrew release automation
  - This is silly...


## [0.11.3] (2022-09-19)

### Testing / CI
- Minor correction to Homebrew release automation


## [0.11.2] (2022-09-19)

There are additions but they're so minor you get 'em for free in a patch
release! ;)

### Added
- Add runacton wrapper to run .act files using shebang [#238]
  - Write an Acton program in a .act file and add shebang line at top:
    - `#!/usr/bin/env runacton`
  - ... and then run the .act file. It will be seamlessly compiled and executed!
    Magic *whosh*

### Testing / CI
- Homebrew Formula moved to actonlang/acton repo [#868]
  - Building a brew bottle is now part of regular CI testing
  - Ensures that our Homebrew Formula is correct with regards to dependencies
    etc, which has previously been a long standing issue
  - mirrored to actonlang/homebrew-acton when we release
- Retry DB test jobs [#853]
  - No longer have to manually re-run CI jobs on failures
  - Retry just the DB test itself, which takes a few seconds instead of
    rerunning entire CI job which takes minutes
- New automatic release process
  - Removes adding git tag as manual step
  - Now push branch `release-vX.Y.Z` updating `common.mk` & version in
    `CHANGELOG.md`, once this PR is merged, a new workflow adds the git tag
    which in turn triggers the release build


## [0.11.1] (2022-09-14)

### Testing / CI
- Fix APT repo job


## [0.11.0] (2022-09-14)

### Added
- Apple M1 / M2 CPUs are now supported [#823]
  - aarch64 calling conventions are different for variadic vs fixed functions
    and this is a problem when we alias a fixed function as a variadic function,
    which is exactly what we did in a number of places in the stdlib where we
    manually write C code
  - Now fixed by calling $function2, $function3 etc for 2 vs 3 args
- `actonc new foobar` will create a new project called foobar according to the
  standard project directory layout
- Completely rewritten IO system & RTS workers [#698]
  - libuv is now used for all IO operations instead of our own home grown IO
    subsystem.
  - Rather than a single thread dedicated to IO, all RTS worker threads now also
    perform IO work. IO actors are pinned to a particular worker thread on
    initialization.
- New `net` module [#733]
  - replaces `env.connect()` & `env.listen()`
  - adds DNS lookup functions
- New `process` module [#752] [#796] [#797] [#798] [#799] [#800] [#801] [#804]
  [#808]
  - runs sub-processes
- New `file` module which allows reading and writing files [#806]
  - Replaces `env.openR` & `env.openW`
- New `json` module to encode and decode Acton data to JSON document (strings)
  [#829]
  - built on yyjson C library, which is a very fast (3.5GB/s) JSON library
- Do token based authentication
  - Capability based authentication has previously been based around access to
    the env actor, which was initially fed into the system as an argument to the
    root actor
  - We wanted to modularize the code of the env actor and so instead we've opted
    to use a token based authentication scheme
  - A WorldAuth token is passed to the root actor, accessible as `env.auth`
  - Tokens are organized in a hierarchy, e.g.
    - WorldAuth > NetAuth > TCPAuth > TCPConnectAuth
  - Performing actions always require most specific auth token
    - This is to encourage users NOT to pass around the WorldAuth token but make
      it more specific
  - For example creating `net.TCPIPConnection` requires a `TCPConnectAuth` token
- actonc now outputs some information about what it is doing per default [#840]
  - Previous quieter output can be achieved with `--quiet`
  - `--timing` includes extra timing information on how long compiler passes and
    other operations take
  - all `--verbose` output now under `--debug`
- actonc now takes a lock on a project when compiling, which ensures that two
  invokations of actonc to build the same project do not step on each others
  toes [#760]
  - lock is implemented using flock(), so even if actonc dies and lock file
    stays in place, it is not considered locked (flock only keeps lock while
    process that acquired lock is running)
  - Our own stdlib is built concurrently with development and release profile,
    which can now be run "concurrently", i.e. we do not have to ensure
    serialization of these two builds from the Makefile and since all other
    targets are run concurrenctly this simplifies the Makefile quite a bit,
    however since there is a lock there won't be an actual concurrent build
- actonc now automatically sets the root actor to `main`, if a program contains
  such an actor. This means `--root` argument is mostly superfluous now [#726]
- actonc --root argument now takes a qualified name, like <module>.<actor>
  [#628]
  - this is required to build an executable in a project with:
    `actonc build --root test.main`
- RTS has improved logging, including timestamps, log levels etc. Also supports
  file output [#584]
  - Log output is sent to stderr
  - RTS worker thread id is included so it is now easier to follow what a
    particular thread is doing.
  - stderr output has millisecond time resolution
  - file output (--rts-log-path) has nanosecond precision
  - Using pretty, short relative paths
- ActonDB has improved logging, including timestamps, log levels etc and
  supports file output [#588]
  - supports logging to file with --log-file
  - similar implementation as RTS (based on same log.c library but modified)
- actonc automatically detects stub mode compilation based on presence of .c
  file [#601] [#624]
- actonc supports new .ext.c style definition of C functions where individual
  functions in an .act file can be externally defined in the .ext.c file by
  using `NotImplemented` as the function body [#706]
- actonc is now aware of development / release profile [#599] [#612]
  - output placed in correct location, i.e. out/rel or out/dev
- actonc now supports custom compilation of modules via Makefile [#602]
  - if a module is to be stub compiled (i.e. there is a .act file with a
    corresponding .c file) then if there is also a Makefile in the project root,
    actonc will run make for the corresponding target, e.g. `make out/rel/foo.o`
- actonc now has concept of commands [#608]
  - like `actonc build` which will build an Acton project
- stdlib is now compiled from actonc as a Acton project [#599]
- `__builtin__.act` has been moved from stdlib to `builtin/ty`, which is also an
  Acton project [#623]
  - `__builtin__.act` really is special, like it's an implicit dependency for
    everything else, and trying to add extra logic to get it to build first when
    building the stdlib project doesn't make sense; it's now special rules in
    the Acton Makefile
- Improve DB schema creation messages [#586]
  - Messages contained "test", which is misleading. The DB server creates the
    schemas, i.e. the schema is hard-coded. This is per design and a
    simplification (no need for schema management RPCs) as the DB and RTS are
    tightly coupled anyway.
- ActonDB will now gossip RTS node membership, forming the foundation for doing
  distributed computing
- ActonDB monitor membership information now contains all nodes [#645]
- RTS mon now has a membership view [#645]
- `bytes` type added [#655]
- Library dependencies are now included in the Acton distribution [#698]
- Added `__repr__` method to class value & subclasses [#685]
- Added Ord instances for lists & dicts [#719]

### Changed
- `after` now takes a float argument [#846]
  - Allows sub-second delays
- IO subsystem has been replaced with libuv
- `env.connect()`, `env.listen()` has been replaced with `net` module, i.e.
  `net.TCPIPConnection` and `net.TCPListener`
- file access via `env` has been replaced with the `file` module
- RTS log output is now sent to stderr rather than stdout
- `actonc dump foo.ty` now takes the filename of the `.ty` file to dump as a
  positional argument rather than the old way of using an option (`actonc dump
  --file foo.ty`)

### Fixed
- Avoid segfault in actondb due to uninitialized mon fds [#627] [#633]
- Exceptions during build of executables no longer deletes produced .ty files [#629]
- Fixed DB server & client issues leading to segfaults [#559]
  - Pass skiplist keys by reference
  - Fix duplicate nonces in msg_callbacks skiplist
  - Extend lock protection over msg_callbacks
- DB client no longer asserts & exits on perror [#574]
  - Now handles more errors rather than bailing out
- Properly initialize fd_data entries [#571]
  - Sometimes a slot wasn't properly initialized, which would lead to incorrect
    behavior
- RTS now cleans up and closes fd on EOF [#570]
- RTS fd array is now 1024 slots long [#570]
  - Used to be 100, which means we can address up to 100 fds. Default fd limit
    on most Linuxes is 1024, so we align on that. The proper fix is to have a
    dynamic structure for fd or set it to the same value as the limit (but
    that's bad for large values).
- RTS uses sigaction instead of signal, which should tighten up some edge cases
  [#587]
- Do not print log message on new connection in RTS / env [#607]
- Correct Debian package dependencies [#625]
  - We used the wrong dependencies, shared libraries, when we should have the
    development libraries available, since we are not a "normal" application but
    a compiler, so when we in turn build programs we want to link them as
    statically as possible (sort of, not including libc but most other things)
  - Now installing the .deb file will pull in all the correct dependencies on
    Debian 11 / bullseye and Ubuntu 20.04
- Correct handling of plain and raw bytes / string literals [#655] [#657]
- UTF-8 encoding is now enforced for source files
- All library dependencies are now included in the Acton [#693]
  - For example libuv, libutf8proc, libbsd (on Linux)
  - No longer partially linking some modules like math & numpy
  - We used to partially link in e.g. libbsd into math
    - numpy imports math so importing both math and numpy means we got duplicate
      symbols
    - This was likely a faulty design in the first place as it lead to symbol
      collisions
  - Now all library dependencies are part of the Acton distribution and are
    linked in with the final application at actonc build time
  - Files are stored as e.g. dist/lib/libuv_a.a. The _a suffix is to ensure we
    get the statically compiled library and do not link with a shared .so
    library if one happens to be present on the system.
- C lib guide rewritten for new .ext.c style [#766][#766]
- Custom make file invocations are now more idempotent [#845]
  - Avoid copying .h files which forces make to rebuild targets
    

### Testing / CI
- Tasty (Haskell test library & runner) is now used for testing actonc. Most
  tests have been migrated from test/Makefile to compiler/test.hs [#631]
  - Tasty offers different style testing; unit, golden, property etc, with
    flexible runners that can execute tests in paralell. Has nice, compact and
    colorized output in the terminal and can output to richer formats as well as
    run benchmarking tests.
  - There are now timeouts for all tests run by Tasty
- TCP servers stress test for opening & closing fds in RTS [#570]
- actonc build of projects have some test cases [#623] [#625]
- Now testing on MacOS 12 [#527]
- Stopped testing on MacOS 10 []
- Now testing on Ubuntu 20.04, 22.04 & 22.10 [#700]
- New test jobs for running actonc and its output on a clean machine [#]
  - This installs acton from a .deb file on Linux and from artifact .zip file on
    Mac
  - Ensure that we have all dependencies declared correctly and that we ship all
    necessary files
  - Running on same platforms as normal test, i.e.:
    - MacOS 11 & 12
    - Debian 11
    - Ubuntu 20.04, 22.04 & 22.10


## [0.10.0] (2022-02-25)

### Added
- actors now have a `__resume__` function that is called by the RTS just after
  actors have been deserialized from the database [#517]
  - This is effectively a generic hook point that can be used by certain actor
    implementations to run code when being resumed from the database
- ListenSocket supports resumption [#529]
  - We cannot restore the previous state of a listening socket since that fd and
    all its associated resources in the kernel etc are gone.
  - The next best thing we can do is tell the application, through the error
    callback, that there is an error with the listen socket and it is then up to
    the application to retry, effectively attempting to listen again
- Connection now supports resumption [#546]
  - Similar to ListenSocket, so that upon resumption we invoke the registered
    error handler so that the application can reconnect
  - Unlike ListenSocket, the error callback must first be registered through
    `on_receive` on the `Connection`
  - What's neat is that any application that attempts to handle reconnects will
    also automatically have code for dealing with Acton based actor migration
    and recovery!!!
- `actonc` now takes `--tempdir` option to write intermediate output (generated
  C) to instead of randomly generated directory, which also means the specified
  directory is kept and not deleted on exit [#516]
  - in the generated directory, there is a `build.sh` file that contains the
    same commands that `actonc` would use to produce the final binary output
    from the source files

### Changed
- `on_receipt` is now called `on_receive` on `Connection` [#522]
- `on_connection` is now called `on_connect` on `env.listen` [#535]
- The error callbacks of Connection & ListenSocket now receive the Connection or
  ListenSocket as an argument so that it is easy to identify which instance the
  error pertains too [#547]
- The main program thread is no longer named `main` [#528]
  - The thread name is reported in various tools like top and ps or when there
    is no thread name, the process name is used
  - The process name is more unique than the main thread name (always "main"),
    so we prefer to use the process name

### Fixed
- Initialize `pthread_getspecific` to `NULL` value [#529]
  - Avoids segfault, in particular on MacOS
- `on_connect` callback is now always handed a connection argument [#538]
  - Every since we split out the error handler this was really the case but the
    function signature indicated that it was maybe a Connection and so all
    application code had to be written defensively, checking if the argument was
    None
  - It will never be None and the signature now matches that so application code
    can be written more cleanly
- Fix TCP client connection on Linux with epoll [#542]
  - Ever since we started supporting epoll natively on Linux, rather than the
    libkqueue shim layer, we have had this regression where TCP client
    connections do not work
  - We registered the same fd with different filters in epoll which resulted in
    an error. It's now fixed by first clearing older flags before
    re-registering the fd.
- ActonDB and DDB libraries are now compiled with debug flags [#529]
  - Unlike other parts of RTS that are compiled with debug flags when `actonc
    --dev` is used, we don't have the same possibility of conditional
    compilation here, so meanwhile the DDB things will now always include debug
    flags


### Testing / CI
- Correct DB test so that the return value is actually inspected [#518]
- Generated files now come with newline [#521]
- Work around current issues with serialization of uninitialized values [#518]
- Remove old RTS DDB test [#530]


## [0.9.1] (2022-02-17)

### Fixed
- Fix ActonDB monitor interface initialization [#514]
  - God knows how this ever worked, but it mostly did on Linux. Mac OS X really
    exposed the errors together with the RTS not halting on DDB errors, which we
    should address through [#431]
- Serialize all manually constructed actors [#512]
  - A new convenience function makes it easier to serialize all manually
    constructed actors to the DB and it is used in various places so that all
    currently known actors are serialized
  - The better fix for most of these actors is probably to have CPS converted
    init functions instead but that's some more code to write which is
    cumbersome for manually defined actors


## [0.9.0] (2022-02-15)

### Added
- Add DB client library statistics [#473]
  - We keep count, sum of time and timing buckets per operation type
  - `actonmon` exposes these metrics over the prometheus HTTP endpoint
- RTS mon interface now uses netstrings as line encoding [#494]
  - Much more robust than the previous implementation which relied on luck
  - netstrings are very simple and can be implemented in a few lines of C or
    Python, so we are still considerably simpler than protobuf or similar
- Add mon interface to ActonDB [#499]
  - We only expose membership information
  - Gives us a nice programmatic interface to query the DB for membership info,
    so we can determine whether our DB cluster has converged or not
- Acton RTS now handles `SIGINT` and `SIGTERM` [#509]
  - RTS will gracefully shutdown upon receiving either `SIGINT` or `SIGTERM`
  - If a second `SIGINT` or `SIGTERM` is received while the RTS is gracefully
    shutting down, it will instead exit immediately
- Add `ListenSocket` actor [#506]
  - `env.listen()` now returns a `ListenSocket`, previously it did not return
    anything, which meant that we never got a "handle" on the socket itself so
    we couldn't for example stop listening on a port.
  - Also means we have a more natural place to add logic for what should happen
    on actor resumption.

### Changed
- `env.listen()` now takes a on_error callback function [#504]
  - Previously the on_connect callback would be invoked with a `None` argument
    on error, which meant it wasn't really an "on connect" handler
  - Now we get separate callbacks so each can be implemented much cleaner
- Enough DDB servers must be specified for configured replication factor [#474]
  - With a replication factor of 3, `--rts-ddb-host` must be specified at least
    3 times to point to 3 DB servers
  - A previous short term fix [#427] assumed all DDB servers were running on the
    same host, typically localhost for testing
  - We now let the user figure it out instead, allowing true multi-node operation
  - Long term fix is still to properly implement gossip protocol

### Fixed
- Fix segfault caused by misaligned uuid.h / libuuid on MacOS [#488]
  - used `uuid.h` from system and uuid lib from util-linux package
- Fix actor instantiation in env.c [#481]
  - We failed to create the DB queue on actor instantiation which would lead to
    errors on later enqueues [#472]
  - [#186] changed the way actors are initiated and code generated by actonc
    uses the new correct way whereas the builtin actors like Env, Connection etc
    defined in `env.c` are manually implemented and still used to old way
  - All actors in `env.c` now use the new correct way!
- Fix epoll detection of disconnect [#469]
  - In addition to listening for `EPOLLHUP` we must detect `EPOLLRDHUP`
- Do not rewrite argv for `--rts-ddb-host` option arguments [#476]
- Fix `--opt=arg` style parsing of argument [#479]
  - Argument value was `t=arg` rather than `arg` due to misplaced parentheses
- Do single line logging [#475]
  - Previously had tasks where first a partial log line would be printed, to be
    completed when the task finished. This looks nice in an interactive terminal
    but if anything else logs meanwhile, the output becomes garbled.
- Cleaned up bootstrap removing `ancestor0` [#481]
- Speed up RTS startup when using the database [#493]
  - A `select()` timeout meant we would always pause for 3 seconds
  - We now avoid the timeout entirely by having a "wakeup pipe" that we can prod
    to wake up the comms thread in the RTS
  - For small programs, like most of our tests, we can now startup 3 DB nodes
    and run the program in 30ms or so whereas previously it would take just over
    3 seconds. 100x improvement!

### Testing / CI
- CI jobs now depend on all "previous jobs" which prevents inconsistencies [#478]
  - There are jobs, like the update-apt-repo job, which depend on previously
    jobs, like test-linux.
  - While the test job for Linux could succeed and thus allow the
    update-apt-repo job to proceed, text-macos could fail, meaning the overall
    pipeline status is failed, yet enough has passed to now run the
    update-apt-repo job. Uploading a new version there but not a similar one for
    Mac OS X causes inconsistencies.
- DB test script (`test_db.py`) now uses Python unittest style rather than
  homegrown functions [#501]
  - Makes it easier and more robust to handle setUp & tearDown
- Ensure app is killed during tearDown as to ensure cleanup [#502]
- The test for RTS with DB now has a new test where the test app uses TCP for
  control and exposing information which should make it much faster and more
  robust than relying on stdout parsing.
  - However, it does not currently support testing DB resumption / recovery as
    our TCP listen sockets do not support resumption


## [0.8.0] (2022-01-14)

### Added
- New RTS mon logging option [#464]
  - This new option makes it possible to write the RTS monitor statistics to a
    log file specified with `--rts-mon-log-path`
  - The first stats snapshot is taken just at startup of the application after
    which subsequent stats snapshots are taken at the specified periodicity. A
    snapshot is always taken just before shutdown.
  - The periodicity is specified by `--rts-mon-log-period` in units of seconds
    and the default value is 30
- New RTS mon output option [#464]
  - It is possible to output the RTS monitor statistics just before the exit of
    program by specifying `--rts-mon-on-exit`
  - The RTS monitor statics are printed to stdout.
- Threads now have names, making it easier to debug [#457]
  - "main", "IO", "Mon Socket" and "Worker X" are the currently used names
- Show RTS options and arguments with `--rts-help` [#465]

### Changed
- stdout is now line buffered [#464]
- `--rts-mon` has been renamed to `--rts-mon-socket-path`
  - Since there are now multiple output options for the RTS monitor statistics
    we use a more specific name

### Fixed
- Avoid slow RTS performance when using DDB & the DDB server is too fast [#453]
  - If the DB server responded quickly enough, the client library would enter a
    pthread_cond_timedwait to wait for the response but it had already arrived
    leading to always hitting the timeout [#449]
  - The effect was that the Acton program would run very slowly as each
    continuation would take one DDB communication timeout to process, which is
    set to 10 seconds
  - The DDB client library has been improved to check for the response within
    the mutex lock to avoid this situation
  - RTS in DDB mode is now fast!
- Acton RTS now shuts down "gracefully" [#460]
  - `env.exit()` previously called `exit()` in C, immediately shutting down the
    application & RTS
  - Any currently running continuation (in another worker thread) would be
    abrubtly killed
  - This has been improved so that the RTS will let worker threads complete any
    currently executing continuation and commit that work before exiting the
    application
- Only do CPU affinity when there are as many worker threads as CPU cores [#447]
  - `--rts-wthreads` can be used to specify the number of worker threads and if
    that number does not align with the number of CPU cores in the machine, we
    will not do CPU pinning
  - Previously, the worker threads that overlapped with available CPU cores
    would be pinned whereas the rest would go unpinned.
- Corrected worker thread count message [#446]
  - Previously, the log message (when using `--rts-verbose`) that shows the
    number of worker threads used when there are few available CPU cores would
    show the incorrect number (`0`) [#445]:
    - `**RTS** Detected 2 CPUs: Using 0 worker threads, due to low CPU count. No CPU affinity used.`
  - RTS was actually using more worker threads but the log message was wrong and
    has now been corrected.
- Corrected actual number of worker threads [#457]
  - While we computed the correct number of worker threads to use, when creating
    the threads we completely failed to use that computed value and instead
    unconditionally spawned as many worker threads as there are CPU cores.
  - There was also an off-by-one error on the number of worker threads.
  - This has all been corrected so the correct number of worker threads is now
    created and there is a test case to prove it.


## [0.7.4] (2022-01-06)

### Fixed
- env actor is serialized to database backend during bootstrap [#430]
  - Actor serialization ("snapshotting") to the database usually happens when a
    continuation (roughly an actor method) has been run
  - The env actor might never run, which meant it might not have been
    serialized to the DB, so when resuming an Acton application from the
    database, the env actor could be missing leading to a segfault [#408]
- RTS now connects to all DB nodes to enable replication factor >1 [#427]
  - This is a short term fix [#409]
  - Longer term, the client DB gossip protocol will be enhanced to deal with
    this properly [#432]
  - Tests now using 3 DB nodes
- Fix DB Membership signaling on DB server crash [#429]
- The RTS with DDB test is now using 3 DB nodes and replication factor 3 [#434]
- Avoid some C errors so we compile on Ubuntu [#428]


## [0.7.3] (2022-01-03)

### Fixed
- Fix segfaults in RTS argument parsing [#420]
  - Missing argument to option would previously lead to segfault, which is now
    fixed [#419]
  - Passing option arguments with =, like `--rts-wthreads=8` now works
- Various fixes to C lib wrapping document [#418]
- Renamed minienv to env [#417]
  - Only internal change, does not influence what a user of Acton sees
- Now testing RTS using DDB in CI [#425]


## [0.7.2] (2021-12-15)

### Added
- Homebrew formula revamped to support Apple M1 [homebrew-acton#28]
  - Formula now uses brew installed ("system") ghc instead of stack installed
    GHC, which is more idiomatic Homebrew
  - Mac on M1 users, simply do: `brew install actonlang/acton/acton`
    - Acton will be automatically built from source!
  - No pre-built binary packages ("bottles") as our build environment, which is
    using GitHub Action runners, cannot build those
- `actonc` compiler profiles fully implemented [#403]
  - previously, `--dev` only used to enable RTS debug
  - now, all libraries are compiled twice, for dev and rel, and packaged up into
    libActon_dev and libActon_rel archives
  - dev mode is compiled with debug symbols (`-g`)
  - release mode is using optimized code (`-O3`)
  - final program binary is also compiled with the same flags

### Fixed
- The RTS mode using the distributed backend for storing program state is now
  working [#407]


## [0.7.1] (2021-11-23)

There are currently known regressions:
- using RTS together with the distributed backend database is not working

### Fixed
- `actonc` now explicitly using `-no-pie` on Linux [#390]
  - this aligns with how we already build our object files, shipped in
    libActon.a etc


## [0.7.0] (2021-11-23)

There are currently known regressions:
- using RTS together with the distributed backend database is not working

### Added
- Basic support for Apple M1 silicon [#383]
  - Mostly about keeping track of Homebrew paths, since it uses `/opt/homebrew`
    on Apple silicon vs `/usr/local` on Intel CPUs
  - Not thoroughly tested, but Acton compiles and `actonc` appears to produce
    working programs
- *Acton by Example* book [#370] [#371] [#375]
  - https://www.acton-lang.org/learn/acton-by-example/
  - far from complete, but a decent start
  - using mdBook format
  - using svgbob plugin to draw pretty SVG art using ASCII art
  - source in `docs/acton-by-example`
    - source deliberately kept close (same git repo) to Acton itself, so we can
      easily update docs as we update other things
- The number of worker threads is made configurable [#365]
  - Run an acton program with `--rts-wthreads X`
  - As before, number of worker threads defaults to number of logical CPU cores
    (threads)
- RTS statistics and monitoring functionality [#353]
  - Each worker thread keeps some statistics, like:
    - number of sleeps
    - number of continuations executed
    - time spent executing continuation, counted in bucket less than:
      - 100ns, 1us, 10us, 100us, 1ms, 10ms, 100ms, 1s, 10s, 100s, +Inf
    - bookkeeping overhead, like taking internal locks, enqueueing messages etc,
      also counted in buckets
  - `utils/actonmon` is a simple utility to connect to monitor socket, fetch
    statistics and display them
    - can display in fancy table using `--rich` (using Python rich module)
    - defaults to simple no-frills output that have no extra dependencies
    - `--prom` will expose a http server exposing metrics to be consumed by
      Prometheus in the OpenMetrics exposition format
      - can then be displayed in Grafana or similar
- There are now two compilation "profiles"; development & release [#345]
  - `--dev` implies debug symbols are included and RTS debugging is enabled,
    which was previously enabled with `--rts-debug`
  - release mode is the default and does not include debug symbols nor RTS
    debugging
- `actonc --numeric-version` shows a numeric version number [#346]
  - a stable interface to simply display the actonc version number
  - unlike `--version` which stretches across multiple lines and includes the
    versions of cc, the haskell stack used to build actonc etc
- Debian packages are now added as assets to GitHub releases [#369]
  - .deb have always been available as GH Action job artifact
  - For release versions, the .deb was available via the Acton apt repo
  - Now easily possible to grab historic versions as well as pre-release .deb,
    i.e. from main branch by downloading .deb from GitHub release page

### Changed
- Acton compiler now built using Haskell LTS 18.12 [#335]
- `--rts-debug` option replaced `--dev` [#345]
- GitHub Actions now run for PRs and for main branch and tags [#385]
  - Would previously run both for PRs and for push to a branch, resulting in
    duplicate runs

### Fixed
- Significantly improve performance by reducing RTS worker thread wake ups [#360]
  - Best case scenarios is on the scale of 10x performance with drastically
    reduced syscall overhead
- Fix lib path on Mac OS X on x86_64 [#384]
  - Now includes `/usr/local/lib` in library search path
  - This was previously included through some default mechanism but it is now
    explicit
- Make build more idempotent [#333]
- Fix GNU sed check in Makefile [#344]
- Add `#pragma once` to `numpy.h` [#331]
- Avoid regenerating protobuf generated files [#382]
  - Since the generated files are checked into git, we really do not want to
    regenerate them, thus the Make target has been turned into a NOP
- Fix GitHub Action caching issue by adding version cache key [#339]
- Simplify GitHub issue template for bug report [#367]


## [0.6.4] (2021-09-29)

There are currently known regressions:
- using RTS together with the distributed backend database is not working

### Fixed
- `break` & `continue` now works in `for` loops that are CPS fragmented [#325]
  - Using `break` would previously not work in a `for` loop if the loop was
    broken into multiple continuations during the CPS transform. For example,
    this happens when a call to another actor is made in the `for` loop.
- An installed `actonc` can now find `__builtin__.h` [#327]
  - A previous restructuring of files in order to improve the Makefile and build
    organization led to us having to use weirdly long and relative include
    paths. This ultimately led to run time failures of actonc. Since some of
    these files need to be built both when building actonc itself as well as
    when using actonc, the paths must remain the same in source and release
    output. They did not after [#286], which has now been reverted.


## [0.6.3] (2021-09-28)

There are currently known regressions:
- using RTS together with the distributed backend database is not working

### Added
- Acton now has a apt repository - `apt.acton-lang.io` [#320]
  - Version tagged releases are automatically uploaded.

### Changed
- `actonc` now uses `cc` rather than `gcc` [#303]
- Acton project makefiles now use `$(CC)` rather than hardcoding `cc` [#303]
- Acton is now built and tested on debian:bullseye (11, current stable) [#313]

### Fixed
- Debian packages now depend on non-dev libraries for utf8proc & protobuf [#315]
- Makefile restructuring [#304] [#307]
  - backend and compiler Makefiles have now been folded into the top level
    Makefile.
  - DAG is more complete and more things can run correctly in parallel.
  - stack / ghc build now uses 4 parallel threads, for some speedup (55 seconds
    -> 35 seconds on an AMD 5950X). Higher parallelism did not improve things
    much further.
  - Avoid declaring actonc as a PHONY target, which causes constant rebuilds,
    not it actually has proper dependencies defined so make can understand when
    there is nothing to do.
- Debian packages now reflect tip version number [#307] [#308]
  - Previously debian packages had the "base version", like 0.6.2, even when
    built as a pre-release build. `actonc --version` in the package would still
    correctly identify like e.g. `0.6.2.20210924.16.58.23`
  - Now the .deb file also contains the complete build info, like
    `acton_0.6.2.20210924.16.58.23_amd64.deb`


## [0.6.2] (2021-09-23)

### Added
- Linuxbrew build [homebrew-acton#7]
  - Acton can now be installed via Linuxbrew (Homebrew on Linux)

### Fixed
- Constraint grouping to also consider free environment types variables [#277]
  - Previously, this bug in the constraint solver meant that `actonc` could hang
    when compiling certain programs.
- Added missing CPS case to fix return value [#279]
  - Would previously lead to an internal compiler error where the generated C
    code would not compile.
- Fix RTS bug that could lead to segmentation fault [#285]
  - The integrity of a linked list was not preserved during a certain operation
    which would lead to a segmentation fault.
  - The error typically occurred during high load situations.
- Continuation environment now includes all variables [#288]
  - Previously, after the CPS step, the generated continuation was lacking its
    environment which meant some variables were inaccessible.
- The numpy module is now working again [#293]
  - It was broken during a code restructuring and has now been restored.
  - The entire public interface is now contained in numpy.h (not spread over
    multiple .h files as before).
  - numpy.o is partially linked to hide any library dependencies.
  - The same model of not leaking module internals will be used for other
    modules in the future.


## [0.6.1] (2021-09-19)

### Added
- Debian packaging [#60]
  - There is now a .deb produced and uploaded as part of the artifacts for each
    release on GitHub.

### Changed
- RTS now uses a minimum of 4 worker threads [#263]
  - The default is to use as many worker threads as there are CPUs and set CPU
    affinity to map worker threads to CPUs in a 1:1 fashion.
  - The first core is used to run the eventloop that processes I/O and the rest
    runs the main loop that executes actors.
  - On machines with a low CPU count this can be catastrophic. The extreme
    example being a single CPU machine, which consequently will have 0 worker
    threads executing actors. It will only run the eventloop that processes I/O
    and thus is unable to actually run an Acton program.
  - Even on a 2 CPU machine, which would lead to a single worker thread
    executing actors, this can be quite bad.
  - We now run a minimum of 4 worker threads, 1 for the I/O eventloop and 3
    actor processing threads, to get around these problems.


## [0.6.0] (2021-09-17)

Despite a regression in the RTS's distributed mode of operationa, v0.6.0 is
released as improvements in other areas make it the best version of Acton to
date.

### Added
- Acton project concept [#140]
  - An Acton project is a standardized structure for how to organize an Acton
    project:
    - At the root is an `Acton.toml` file. It is currently empty but its
      location denotes the project root.
    - `src/` is the directory in which source files are stored, imports are
      relative to this directory, i.e. `import foo` will import `src/foo.act`
      - imports will also search the system path as before for the stdlib modules
    - `out/` is the output directory in which generated type file (`.ty`) and
      object / library files are written as well as binaries
      - `out/bin` is where executables end up (`actonc --root foo bar.act` will
        produce an executable)
      - `out/types` is where types files go
      - `out/lib` is where object / library files go
  - We used to write compiled output of modules to the system path. To install
    acton on a system, outside of a users home directory, we can no longer write
    to the system path since it is owned by root. Further, we don't want to
    write to a common system path as different users code could collide.
  - Now only the builtins and stdlib modules are in the system path. Other
    compiled output, like type files and object files, are written to the
    project directory.
  - It is still possible to compile individual `.act` files as executabes
    (`--root ROOT`), in which case `actonc` will create a temporary directory
    for intermediate output and write the final file in the same directory as
    the `.act` file. This is to preserve the current behavior when "using acton
    as a scripting language".
  - Overall, the idea is to cater to both:
    - Acton as a scripting language
      - Often a single source file - minimal "project overhead" wanted
    - Acton for large projects
      - Many modules, perhaps producing multiple executables
      - Good project structure necessary to manage it all
- There is now an RTS debug mode [#189]
  - With `actonc --rts-debug`, an Acton program can be compiled with debug
    functionality included.
  - When a debug enabled Acton program is run with `my-program --rts-debug`,
- Argument to configure the replication factor used with the distributed backend
  database [#204]
  - Default is 3, as that is the lowest value that makes sense for a quorum.
  - Read and write quorum is derived from the replication factor / 2 + 1
    - Thus, with replication=3, read/write quorum is 2
- Connecting to multiple database backend servers for redundancy [#206]
  - `--rts-ddb-host` can be specified multiple times to connect to multiple
    backend servers
  - Thus, an RTS compute node can survive a database server going down.
  - The port number can be specified per host by appending it colon separated
    from the hostname, like `--rts-ddb-host localhost:32001`
- Monotonic time function have been added [#152]
  - `time.monotonic()` returning a float.
  - `time.monotonic_ns()` returning nanoseconds as an integer.

### Changed
- RTS now uses epoll on Linux [#243]
  - Was previously written for kqueue, which runs natively on MacOS X.
  - On Linux, a shim, libkqueue, was used to map kqueue calls to epoll.
  - To reduce risk of error and potentially squeeze out more performance, epoll
    is a better choice.
  - Dependency on libkqueue has been removed, which makes it easier to compile
    Acton on more platforms.
- `time` module has been aligned with its Python counterpart [#152] [#197]
  - `time.time()` function now returns a float.
  - New function `time.time_ns()` returns time in nanoseconds as an integer.
  - `RuntimeError` is raised on an error, just like Python
- `actonc --version` now includes verbose output [#212]
  - Previously it was required to run `actonc --version --verbose` to see CC
    information etc. This is now included in the default output of `actonc
    --version` and `--verbose` no longer influences the output.

### Fixed
- `actonc --version` no longer requires a "dummy" argument [#212]
- Fix actor creation and initialization in the RTS [#186]
  - Previously, actor creation and initialization was indeterministic and given
    certain conditions, messages or even actors could be lost, leading to
    system malfunction. One way in which this showed was how certain programs
    would just hang even when they should exit.
  - RTS has been entirely reworked in regards to actor creation and now follows
    the overall language model, which makes things simpler and more robust.


## [0.5.3] (2021-09-13)

### Added
- It is now possible to install Acton on Mac OS X via Homebrew
  - `brew install actonlang/acton/acton`
- Warnings are now generally treated as errors when compiling Acton [#153]
  - Many warnings have been fixed.
  - There are some exceptions added for some warnings.
    - With time these should be reduced.
- Bug triage and prioritization document [#165]
  - see `docs/triage.md`

### Fixed
- Fix internal instantiations of tuples to use `$NEWTUPLE` [#173]
  - For example functions like `divmod` that returns a tuple was using an
    incorrect macro.
- `divmod` now returns correct results. (#))
  - It would previously return wildly incorrect results (integer wraparound
    style) and could lead to segfaults due to incorrect tuple creation
- Greater than or equal (`>=`) now works for integers [#161]
  - It was broken and actually did an equal match.
- Fix header inclusion for numpy use of arc4random functions [#155]
- Situations where `actonc` was unable to unify atoms and ints or infer type
  conversion have now been fixed. [#183]
- Fix variable being out of scope in a function [#174]


## [0.5.2] (2021-08-25)

### Fixed
- It is now possible to raise exceptions [#133] [#137]
  - Previously a naming misalignment between the Acton compiler code generation
    and the builtins of the RTS led to an Internal Compiler Error.
  - BaseException is now also used instead of Exception, as it should.
- Distributed RTS mode has been fixed with regards to actor bootstrap that
  previously lead to duplicate actors [#121]
- An actor method (callback) can now be passed as an argument to another actor
  method [#129]
  - This could previously lead to a segmentation fault during certain
    situations.
- Avoid cleaning away `modules/math.h` [#136]
  - This was due to an outdated Makefile cleaning target
- Type inferencing now works for all dicts [#139]
  - Previously worked for some, for example a dict of strings but not for a dict
    of ints.
- The modules `acton.rts`, `math` and `random` now work correctly [#127]
  - The type signature filed was missing but is now correctly built.
  - There are test cases for these modules but the tests were not run in CI
- More tests are now run in CI [#128]
  - Due to a directory restructuring and assumptions (mother of all evil), some
    tests were previously not run. While working locally on a developers
    computer things worked due to manually compiled files. We failed to detect
    these missing type signature files in CI since the tests were not run
    automatically.
- Type inference is now order independent [#142]
  - There were previously situations in which the type inferencer was unable to
    do its job based on the layout / order of the code.
- `print(foo())` now correctly prints the return value of foo() rather than a
  message reference (due to asynchronous evaluation) [#142]


## [0.5.1] (2021-08-24)

### Fixed
- v0.5.0 was released with an incorrect version number and would identify itself
  as version v0.4.2


## [0.5.0] (2021-08-23)

### Added
- The distributed database backend is enabled in the RTS [#45]
  - this was previously a build time flag
  - it is now run time configuration via `--rts-ddb-host` and `--rts-ddb-port`
  - see `examples/count` for a demo and instructions
- RTS now has a `--rts-verbose` argument to make it more chatty [#45]
- General evaluation of expressions in a boolean context [#107]
  - explicit boolean expressions were already supported and working
  - however, in Python any expression can be evaluated in a boolean context
    which was not properly supported... and it now is!
  - this could be considered a bug fix, like it should go under "Fixed" but it
    is big enough of a thing to warrant being here... almost like new
    functionality, although we probably did intend to support this all along
- Description of development workflow, see `docs/development_workflow.md` [#73]
- A short guide on how to wrap C libraries for use in Acton, see
  `docs/wrapping_c_libraries.md` [#84]
- `time.time()` function [#83]
  - returns the current system time in nanoseconds as an integer
  - `time` is a new module
- `random.randint()` function [#113]
  - `random` is a new module
- `acton.rts.sleep()` function [#95]
  - from a user perspective acts just like Pythons `time.sleep()`
  - it uses `usleep` in C which means it actually sleeps the RTS thread
    executing the actor
    - this is typically a bad thing - we just want to sleep an actor, not the
      RTS thread
    - there are however use cases, like when implementing benchmarking or
      similar.
    - this is why it is under `acton.rts` and not in `time`
  - `acton.rts` is a new module

### Changed
- Refactored Makefile structure to complete DAG [#77]
  - use a single top level Makefile rather than recursive Makefiles
  - only matters if you are doing development on Acton itself
  - backend, being enough of a standalone piece, still has its own Makefile
- `actonc --hgen` and `actonc --cgen` now outputs only code [#82]
  - easier to pipe directly to a file
  - compilation command not included, now available with `actonc --ccmd`
- `actonc` argument `--path` is now called `--syspath` [#93]
  - it is the system path and was already referred to as `syspath` internally
- The build output, when building Acton itself, is now placed in `dist` [#88]
  - makes it considerably easier to produce a release by tarring up its content
  - release size has been reduced to almost half by avoiding unnecessary files
  - the top level directories, like `modules` is now a source directory and no
    longer "the working directory of `actonc`"
- Source code of several modules have been moved from separate subdirs, like
  `math` and `time`, into `modules/`. Less top level clutter! [#99]

### Fixed
- Improved dependency declaration for backend [#77]
  - Only matters if you are building Acton yourself and making changes to the
    backend database


## [0.4.2] (2021-08-05)

### Added
- `tip` releases are now available at stable URLs: [#70]
  - https://github.com/actonlang/acton/releases/download/tip/acton-darwin-x86_64.tar.bz2
  - https://github.com/actonlang/acton/releases/download/tip/acton-linux-x86_64.tar.bz2

### Fixed
- Versioned releases now use correct version number, like `0.4.1` rather than
  the version style used for `tip` releases which include the date & time, like
  `0.4.1.2021.08.05.12.15.37` [#69]
- tip release tar balls now reflect the full tip version in the filename [#71]
  - like `acton-linux-x86_64-0.4.1.20210805.13.46.55.tar.bz2`
  - previously, it would just be `acton-linux-x86_64-0.4.1.tar.bz2`, making it
    difficult to differentiate against the proper 0.4.1 or other nightlies


## [0.4.1] (2021-08-05)

### Added
- `--version --verbose` will print verbose version information [#41]
- Internal compiler errors include information about the C compiler (cc) [#41]
- Acton is now made available as GitHub Releases [#53]
  - pre-built binary releases! Users no longer need to compile Acton themselves
  - available from [Releases page](https://github.com/actonlang/acton/releases)
  - versioned releases, like this v0.4.1, are available
  - latest build from `main` branch is available as `tip`

### Fixed
- Integer subtraction has been fixed [#48]
  - wrong order of operators would previously return wildly incorrect results


## [0.4.0] (2021-07-23)

### Added
- Linux compatibility! [#1] [#14] [#15]
  - it is now possible to compile the Acton compiler (actonc), the backend and
    the RTS on Linux
  - actonc can now compile Acton programs on Linux
  - Linux on x86_64 is tested, no other architectures
  - libkqueue is used on Linux as a compatibility shim between kqueue calls and
    epoll
    - Acton was initially developed on OS X and the RTS therefore uses kqueue
      and not epoll / aio(uring)
- More test cases, in particular the ones for which we have GitHub issues [#21]
- CI runs on Linux too [#15]
  - acton is built and tested on both Linux and OS X
  - all tests are the same across both platforms
- `actonc` has got a `--version` argument

### Changed
- Now uses Haskell lts-17.14 instead of lts-13.0 [#2]

### Removed
- The project repository has been cleaned up overall

### Fixed
- `actonc` now detects and reports internal compiler errors [#28]
  - happens when gcc fails to compile the C code that actonc generates
- A bunch of compiler surprises have been made less surprising
  - see git log for details ;)


## [0.3.0] (2021-04-14)

### Added
- Acton is now public and published at its new [home on
  Github](https://github.com/actonlang/acton/)
- Added basic (working) build instructions
- A basic test suite with a few tests, including some of the examples being
  reused for testing
- GitHub Actions is used as CI to build and test Acton
  - Mac OS X / Darwin is the only platform used for testing Acton

### Changed
- distributed database backend is disabled in builds per default
  - while working, it is too rough around the edges to be enabled per default
  - in particular, it needs to be made run time configurable


## 0.2.0 (a long long time ago, like 2019)

This is a sort of fictitious release that roughly maps to the prehistoric era
before recorded time. There was a git log but no real version keeping.

0.2.0 was the first ever version of the "new compiler". It wasn't 0.1 because in
an earlier prehistoric era, another system existed which could be called the
first incarnation of Acton. It was more of a proof of concept based on Python as
a runtime and with a hacked up Cassandra database as a backend store. Since
then, this second incarnation has been in focus and 0.2.0 was its first version.


[#1]: https://github.com/actonlang/acton/pull/1
[#2]: https://github.com/actonlang/acton/pull/2
[#7]: https://github.com/actonlang/acton/pull/7
[#14]: https://github.com/actonlang/acton/pull/14
[#15]: https://github.com/actonlang/acton/pull/15
[#21]: https://github.com/actonlang/acton/pull/21
[#28]: https://github.com/actonlang/acton/pull/28
[#14]: https://github.com/actonlang/acton/pull/14
[#15]: https://github.com/actonlang/acton/pull/15
[#21]: https://github.com/actonlang/acton/pull/21
[#28]: https://github.com/actonlang/acton/pull/28
[#41]: https://github.com/actonlang/acton/pull/41
[#45]: https://github.com/actonlang/acton/pull/45
[#48]: https://github.com/actonlang/acton/pull/48
[#53]: https://github.com/actonlang/acton/pull/53
[#60]: https://github.com/actonlang/acton/pull/60
[#69]: https://github.com/actonlang/acton/pull/69
[#70]: https://github.com/actonlang/acton/pull/70
[#71]: https://github.com/actonlang/acton/pull/71
[#73]: https://github.com/actonlang/acton/pull/73
[#77]: https://github.com/actonlang/acton/pull/77
[#82]: https://github.com/actonlang/acton/pull/82
[#83]: https://github.com/actonlang/acton/pull/83
[#84]: https://github.com/actonlang/acton/pull/84
[#88]: https://github.com/actonlang/acton/pull/88
[#93]: https://github.com/actonlang/acton/pull/93
[#95]: https://github.com/actonlang/acton/pull/95
[#99]: https://github.com/actonlang/acton/pull/99
[#107]: https://github.com/actonlang/acton/pull/107
[#113]: https://github.com/actonlang/acton/pull/113
[#121]: https://github.com/actonlang/acton/pull/121
[#127]: https://github.com/actonlang/acton/pull/127
[#128]: https://github.com/actonlang/acton/pull/128
[#129]: https://github.com/actonlang/acton/pull/129
[#133]: https://github.com/actonlang/acton/pull/133
[#136]: https://github.com/actonlang/acton/pull/136
[#137]: https://github.com/actonlang/acton/pull/137
[#139]: https://github.com/actonlang/acton/pull/139
[#140]: https://github.com/actonlang/acton/pull/140
[#142]: https://github.com/actonlang/acton/pull/142
[#146]: https://github.com/actonlang/acton/issues/146
[#152]: https://github.com/actonlang/acton/pull/152
[#153]: https://github.com/actonlang/acton/pull/153
[#155]: https://github.com/actonlang/acton/pull/155
[#161]: https://github.com/actonlang/acton/pull/161
[#165]: https://github.com/actonlang/acton/pull/165
[#173]: https://github.com/actonlang/acton/pull/173
[#174]: https://github.com/actonlang/acton/pull/174
[#183]: https://github.com/actonlang/acton/pull/183
[#186]: https://github.com/actonlang/acton/pull/186
[#189]: https://github.com/actonlang/acton/pull/189
[#197]: https://github.com/actonlang/acton/pull/197
[#204]: https://github.com/actonlang/acton/pull/204
[#206]: https://github.com/actonlang/acton/pull/206
[#212]: https://github.com/actonlang/acton/pull/212
[#238]: https://github.com/actonlang/acton/issues/238
[#243]: https://github.com/actonlang/acton/pull/243
[#263]: https://github.com/actonlang/acton/pull/264
[#277]: https://github.com/actonlang/acton/pull/277
[#279]: https://github.com/actonlang/acton/pull/279
[#285]: https://github.com/actonlang/acton/pull/285
[#286]: https://github.com/actonlang/acton/pull/286
[#288]: https://github.com/actonlang/acton/pull/288
[#293]: https://github.com/actonlang/acton/pull/293
[#303]: https://github.com/actonlang/acton/pull/303
[#304]: https://github.com/actonlang/acton/pull/304
[#307]: https://github.com/actonlang/acton/pull/307
[#308]: https://github.com/actonlang/acton/pull/308
[#313]: https://github.com/actonlang/acton/pull/313
[#315]: https://github.com/actonlang/acton/pull/315
[#320]: https://github.com/actonlang/acton/pull/320
[#325]: https://github.com/actonlang/acton/pull/325
[#327]: https://github.com/actonlang/acton/pull/327
[#331]: https://github.com/actonlang/acton/pull/331
[#333]: https://github.com/actonlang/acton/pull/333
[#335]: https://github.com/actonlang/acton/pull/335
[#339]: https://github.com/actonlang/acton/pull/339
[#344]: https://github.com/actonlang/acton/pull/344
[#345]: https://github.com/actonlang/acton/pull/345
[#346]: https://github.com/actonlang/acton/pull/346
[#353]: https://github.com/actonlang/acton/pull/353
[#360]: https://github.com/actonlang/acton/pull/360
[#365]: https://github.com/actonlang/acton/pull/365
[#367]: https://github.com/actonlang/acton/pull/367
[#369]: https://github.com/actonlang/acton/pull/369
[#370]: https://github.com/actonlang/acton/pull/370
[#371]: https://github.com/actonlang/acton/pull/371
[#374]: https://github.com/actonlang/acton/issues/374
[#375]: https://github.com/actonlang/acton/pull/375
[#382]: https://github.com/actonlang/acton/pull/382
[#383]: https://github.com/actonlang/acton/pull/383
[#384]: https://github.com/actonlang/acton/pull/384
[#385]: https://github.com/actonlang/acton/pull/385
[#390]: https://github.com/actonlang/acton/pull/390
[#403]: https://github.com/actonlang/acton/pull/403
[#407]: https://github.com/actonlang/acton/pull/407
[#408]: https://github.com/actonlang/acton/issues/408
[#409]: https://github.com/actonlang/acton/issues/409
[#417]: https://github.com/actonlang/acton/pull/417
[#418]: https://github.com/actonlang/acton/pull/418
[#419]: https://github.com/actonlang/acton/issues/419
[#420]: https://github.com/actonlang/acton/pull/420
[#425]: https://github.com/actonlang/acton/pull/425
[#427]: https://github.com/actonlang/acton/pull/427
[#428]: https://github.com/actonlang/acton/pull/428
[#429]: https://github.com/actonlang/acton/pull/429
[#430]: https://github.com/actonlang/acton/pull/430
[#431]: https://github.com/actonlang/acton/issues/431
[#432]: https://github.com/actonlang/acton/issues/432
[#434]: https://github.com/actonlang/acton/pull/434
[#445]: https://github.com/actonlang/acton/issues/445
[#446]: https://github.com/actonlang/acton/pull/446
[#447]: https://github.com/actonlang/acton/pull/447
[#449]: https://github.com/actonlang/acton/issues/449
[#453]: https://github.com/actonlang/acton/pull/453
[#457]: https://github.com/actonlang/acton/pull/457
[#460]: https://github.com/actonlang/acton/pull/460
[#464]: https://github.com/actonlang/acton/pull/464
[#465]: https://github.com/actonlang/acton/pull/465
[#469]: https://github.com/actonlang/acton/pull/469
[#472]: https://github.com/actonlang/acton/issues/472
[#473]: https://github.com/actonlang/acton/pull/473
[#474]: https://github.com/actonlang/acton/pull/474
[#475]: https://github.com/actonlang/acton/pull/475
[#476]: https://github.com/actonlang/acton/pull/476
[#478]: https://github.com/actonlang/acton/pull/478
[#479]: https://github.com/actonlang/acton/pull/479
[#481]: https://github.com/actonlang/acton/pull/481
[#488]: https://github.com/actonlang/acton/pull/488
[#493]: https://github.com/actonlang/acton/pull/493
[#494]: https://github.com/actonlang/acton/pull/494
[#499]: https://github.com/actonlang/acton/pull/499
[#501]: https://github.com/actonlang/acton/pull/501
[#502]: https://github.com/actonlang/acton/pull/502
[#504]: https://github.com/actonlang/acton/pull/504
[#506]: https://github.com/actonlang/acton/pull/506
[#509]: https://github.com/actonlang/acton/pull/509
[#512]: https://github.com/actonlang/acton/pull/512
[#514]: https://github.com/actonlang/acton/pull/514
[#516]: https://github.com/actonlang/acton/pull/516
[#517]: https://github.com/actonlang/acton/pull/517
[#518]: https://github.com/actonlang/acton/pull/518
[#521]: https://github.com/actonlang/acton/pull/521
[#522]: https://github.com/actonlang/acton/pull/522
[#524]: https://github.com/actonlang/acton/issues/524
[#527]: https://github.com/actonlang/acton/issues/527
[#528]: https://github.com/actonlang/acton/pull/528
[#529]: https://github.com/actonlang/acton/pull/529
[#530]: https://github.com/actonlang/acton/pull/530
[#535]: https://github.com/actonlang/acton/pull/535
[#538]: https://github.com/actonlang/acton/pull/538
[#542]: https://github.com/actonlang/acton/pull/542
[#546]: https://github.com/actonlang/acton/pull/546
[#547]: https://github.com/actonlang/acton/issues/547
[#559]: https://github.com/actonlang/acton/pull/559
[#570]: https://github.com/actonlang/acton/pull/570
[#571]: https://github.com/actonlang/acton/pull/571
[#574]: https://github.com/actonlang/acton/pull/574
[#584]: https://github.com/actonlang/acton/pull/584
[#586]: https://github.com/actonlang/acton/pull/586
[#587]: https://github.com/actonlang/acton/pull/587
[#588]: https://github.com/actonlang/acton/pull/588
[#599]: https://github.com/actonlang/acton/pull/599
[#601]: https://github.com/actonlang/acton/pull/601
[#602]: https://github.com/actonlang/acton/pull/602
[#607]: https://github.com/actonlang/acton/pull/607
[#608]: https://github.com/actonlang/acton/pull/608
[#612]: https://github.com/actonlang/acton/pull/612
[#623]: https://github.com/actonlang/acton/pull/623
[#624]: https://github.com/actonlang/acton/pull/624
[#625]: https://github.com/actonlang/acton/pull/625
[#627]: https://github.com/actonlang/acton/issues/627
[#628]: https://github.com/actonlang/acton/pull/628
[#629]: https://github.com/actonlang/acton/pull/629
[#631]: https://github.com/actonlang/acton/pull/631
[#633]: https://github.com/actonlang/acton/pull/633
[#645]: https://github.com/actonlang/acton/pull/645
[#655]: https://github.com/actonlang/acton/pull/655
[#685]: https://github.com/actonlang/acton/pull/685
[#693]: https://github.com/actonlang/acton/pull/693
[#698]: https://github.com/actonlang/acton/pull/698
[#700]: https://github.com/actonlang/acton/pull/700
[#706]: https://github.com/actonlang/acton/pull/706
[#719]: https://github.com/actonlang/acton/pull/719
[#726]: https://github.com/actonlang/acton/pull/726
[#733]: https://github.com/actonlang/acton/pull/733
[#752]: https://github.com/actonlang/acton/pull/752
[#760]: https://github.com/actonlang/acton/pull/760
[#788]: https://github.com/actonlang/acton/issues/788
[#806]: https://github.com/actonlang/acton/pull/806
[#808]: https://github.com/actonlang/acton/pull/808
[#823]: https://github.com/actonlang/acton/pull/823
[#829]: https://github.com/actonlang/acton/pull/829
[#835]: https://github.com/actonlang/acton/issues/835
[#840]: https://github.com/actonlang/acton/pull/840
[#845]: https://github.com/actonlang/acton/pull/845
[#846]: https://github.com/actonlang/acton/pull/846
[#849]: https://github.com/actonlang/acton/issues/849
[#853]: https://github.com/actonlang/acton/issues/853
[#868]: https://github.com/actonlang/acton/pull/868
[#869]: https://github.com/actonlang/acton/issues/869
[#882]: https://github.com/actonlang/acton/issues/882
[#885]: https://github.com/actonlang/acton/issues/885
[#887]: https://github.com/actonlang/acton/issues/887
[#890]: https://github.com/actonlang/acton/issues/890
[#892]: https://github.com/actonlang/acton/pull/892
[#900]: https://github.com/actonlang/acton/pull/900
[#907]: https://github.com/actonlang/acton/issues/907
[#910]: https://github.com/actonlang/acton/pull/910
[#913]: https://github.com/actonlang/acton/issues/913
[#916]: https://github.com/actonlang/acton/pull/916
[#917]: https://github.com/actonlang/acton/pull/917
[#922]: https://github.com/actonlang/acton/pull/922
[#926]: https://github.com/actonlang/acton/issues/926
[#925]: https://github.com/actonlang/acton/pull/925
[#929]: https://github.com/actonlang/acton/pull/929
[#932]: https://github.com/actonlang/acton/pull/932
[#941]: https://github.com/actonlang/acton/issues/941
[#949]: https://github.com/actonlang/acton/pull/949
[#950]: https://github.com/actonlang/acton/pull/950
[#951]: https://github.com/actonlang/acton/issues/951
[#955]: https://github.com/actonlang/acton/pull/955
[#957]: https://github.com/actonlang/acton/pull/957
[#969]: https://github.com/actonlang/acton/issues/969
[#971]: https://github.com/actonlang/acton/pull/971
[#972]: https://github.com/actonlang/acton/issues/972
[#976]: https://github.com/actonlang/acton/pull/976
[#984]: https://github.com/actonlang/acton/pull/984
[#988]: https://github.com/actonlang/acton/pull/988
[#1003]: https://github.com/actonlang/acton/issues/1003
[#1020]: https://github.com/actonlang/acton/pull/1020
[#1027]: https://github.com/actonlang/acton/issues/1027
[#1029]: https://github.com/actonlang/acton/issues/1029
[#1047]: https://github.com/actonlang/acton/issues/1047
[#1050]: https://github.com/actonlang/acton/issues/1050
[#1053]: https://github.com/actonlang/acton/pull/1053
[#1054]: https://github.com/actonlang/acton/pull/1054
[#1055]: https://github.com/actonlang/acton/pull/1055
[#1056]: https://github.com/actonlang/acton/pull/1056
[#1058]: https://github.com/actonlang/acton/pull/1058
[#1060]: https://github.com/actonlang/acton/pull/1060
[#1065]: https://github.com/actonlang/acton/pull/1065
[#1068]: https://github.com/actonlang/acton/pull/1068
[#1076]: https://github.com/actonlang/acton/pull/1076
[#1087]: https://github.com/actonlang/acton/pull/1087
[#1088]: https://github.com/actonlang/acton/pull/1088
[#1089]: https://github.com/actonlang/acton/pull/1089
[#1091]: https://github.com/actonlang/acton/issues/1091
[#1093]: https://github.com/actonlang/acton/pull/1093
[#1097]: https://github.com/actonlang/acton/pull/1097
[#2253]: https://github.com/actonlang/acton/pull/2253
[#2254]: https://github.com/actonlang/acton/pull/2254
[#2256]: https://github.com/actonlang/acton/pull/2256
[#2257]: https://github.com/actonlang/acton/pull/2257
[#2258]: https://github.com/actonlang/acton/pull/2258
[#2259]: https://github.com/actonlang/acton/pull/2259
[#2261]: https://github.com/actonlang/acton/pull/2261
[#2262]: https://github.com/actonlang/acton/pull/2262

[#41]: https://github.com/actonlang/acton/pull/41
[#45]: https://github.com/actonlang/acton/pull/45
[#48]: https://github.com/actonlang/acton/pull/48
[#53]: https://github.com/actonlang/acton/pull/53
[#60]: https://github.com/actonlang/acton/pull/60
[#69]: https://github.com/actonlang/acton/pull/69
[#126]: https://github.com/actonlang/acton/pull/126
[#657]: https://github.com/actonlang/acton/pull/657
[#766]: https://github.com/actonlang/acton/pull/766
[#796]: https://github.com/actonlang/acton/pull/796
[#797]: https://github.com/actonlang/acton/pull/797
[#798]: https://github.com/actonlang/acton/pull/798
[#799]: https://github.com/actonlang/acton/pull/799
[#800]: https://github.com/actonlang/acton/pull/800
[#801]: https://github.com/actonlang/acton/pull/801
[#804]: https://github.com/actonlang/acton/pull/804
[#812]: https://github.com/actonlang/acton/pull/812
[#973]: https://github.com/actonlang/acton/pull/973
[#1010]: https://github.com/actonlang/acton/pull/1010
[#1061]: https://github.com/actonlang/acton/pull/1061
[#1077]: https://github.com/actonlang/acton/pull/1077
[#1080]: https://github.com/actonlang/acton/pull/1080
[#1092]: https://github.com/actonlang/acton/pull/1092
[#1103]: https://github.com/actonlang/acton/pull/1103
[#1105]: https://github.com/actonlang/acton/pull/1105
[#1106]: https://github.com/actonlang/acton/pull/1106
[#1107]: https://github.com/actonlang/acton/pull/1107
[#1110]: https://github.com/actonlang/acton/pull/1110
[#1111]: https://github.com/actonlang/acton/pull/1111
[#1112]: https://github.com/actonlang/acton/pull/1112
[#1115]: https://github.com/actonlang/acton/pull/1115
[#1118]: https://github.com/actonlang/acton/pull/1118
[#1119]: https://github.com/actonlang/acton/pull/1119
[#1124]: https://github.com/actonlang/acton/pull/1124
[#1127]: https://github.com/actonlang/acton/pull/1127
[#1136]: https://github.com/actonlang/acton/pull/1136
[#1137]: https://github.com/actonlang/acton/pull/1137
[#1140]: https://github.com/actonlang/acton/pull/1140
[#1141]: https://github.com/actonlang/acton/pull/1141
[#1144]: https://github.com/actonlang/acton/pull/1144
[#1145]: https://github.com/actonlang/acton/pull/1145
[#1148]: https://github.com/actonlang/acton/pull/1148
[#1149]: https://github.com/actonlang/acton/pull/1149
[#1150]: https://github.com/actonlang/acton/pull/1150
[#1160]: https://github.com/actonlang/acton/pull/1160
[#1162]: https://github.com/actonlang/acton/pull/1162
[#1169]: https://github.com/actonlang/acton/pull/1169
[#1172]: https://github.com/actonlang/acton/pull/1172
[#1174]: https://github.com/actonlang/acton/pull/1174
[#1176]: https://github.com/actonlang/acton/pull/1176
[#1177]: https://github.com/actonlang/acton/pull/1177
[#1181]: https://github.com/actonlang/acton/pull/1181
[#1185]: https://github.com/actonlang/acton/pull/1185
[#1186]: https://github.com/actonlang/acton/pull/1186
[#1188]: https://github.com/actonlang/acton/pull/1188
[#1192]: https://github.com/actonlang/acton/pull/1192
[#1193]: https://github.com/actonlang/acton/pull/1193
[#1194]: https://github.com/actonlang/acton/pull/1194
[#1196]: https://github.com/actonlang/acton/pull/1196
[#1197]: https://github.com/actonlang/acton/pull/1197
[#1198]: https://github.com/actonlang/acton/pull/1198
[#1199]: https://github.com/actonlang/acton/pull/1199
[#1202]: https://github.com/actonlang/acton/pull/1202
[#1203]: https://github.com/actonlang/acton/pull/1203
[#1206]: https://github.com/actonlang/acton/pull/1206
[#1207]: https://github.com/actonlang/acton/pull/1207
[#1208]: https://github.com/actonlang/acton/pull/1208
[#1210]: https://github.com/actonlang/acton/pull/1210
[#1211]: https://github.com/actonlang/acton/pull/1211
[#1216]: https://github.com/actonlang/acton/pull/1216
[#1217]: https://github.com/actonlang/acton/pull/1217
[#1219]: https://github.com/actonlang/acton/pull/1219
[#1220]: https://github.com/actonlang/acton/pull/1220
[#1225]: https://github.com/actonlang/acton/pull/1225
[#1226]: https://github.com/actonlang/acton/pull/1226
[#1228]: https://github.com/actonlang/acton/pull/1228
[#1235]: https://github.com/actonlang/acton/pull/1235
[#1237]: https://github.com/actonlang/acton/pull/1237
[#1246]: https://github.com/actonlang/acton/pull/1246
[#1249]: https://github.com/actonlang/acton/pull/1249
[#1256]: https://github.com/actonlang/acton/pull/1256
[#1258]: https://github.com/actonlang/acton/pull/1258
[#1260]: https://github.com/actonlang/acton/pull/1260
[#1262]: https://github.com/actonlang/acton/pull/1262
[#1263]: https://github.com/actonlang/acton/pull/1263
[#1264]: https://github.com/actonlang/acton/pull/1264
[#1265]: https://github.com/actonlang/acton/pull/1265
[#1267]: https://github.com/actonlang/acton/pull/1267
[#1269]: https://github.com/actonlang/acton/pull/1269
[#1270]: https://github.com/actonlang/acton/pull/1270
[#1274]: https://github.com/actonlang/acton/pull/1274
[#1277]: https://github.com/actonlang/acton/pull/1277
[#1278]: https://github.com/actonlang/acton/pull/1278
[#1279]: https://github.com/actonlang/acton/pull/1279
[#1282]: https://github.com/actonlang/acton/pull/1282
[#1283]: https://github.com/actonlang/acton/pull/1283
[#1284]: https://github.com/actonlang/acton/pull/1284
[#1303]: https://github.com/actonlang/acton/pull/1303
[#1304]: https://github.com/actonlang/acton/pull/1304
[#1309]: https://github.com/actonlang/acton/pull/1309
[#1316]: https://github.com/actonlang/acton/pull/1316
[#1323]: https://github.com/actonlang/acton/pull/1323
[#1325]: https://github.com/actonlang/acton/pull/1325
[#1329]: https://github.com/actonlang/acton/pull/1329
[#1331]: https://github.com/actonlang/acton/pull/1331
[#1332]: https://github.com/actonlang/acton/pull/1332
[#1333]: https://github.com/actonlang/acton/pull/1333
[#1334]: https://github.com/actonlang/acton/pull/1334
[#1336]: https://github.com/actonlang/acton/pull/1336
[#1337]: https://github.com/actonlang/acton/pull/1337
[#1338]: https://github.com/actonlang/acton/pull/1338
[#1340]: https://github.com/actonlang/acton/pull/1340
[#1341]: https://github.com/actonlang/acton/pull/1341
[#1343]: https://github.com/actonlang/acton/pull/1343
[#1344]: https://github.com/actonlang/acton/pull/1344
[#1345]: https://github.com/actonlang/acton/pull/1345
[#1346]: https://github.com/actonlang/acton/pull/1346
[#1348]: https://github.com/actonlang/acton/pull/1348
[#1349]: https://github.com/actonlang/acton/pull/1349
[#1365]: https://github.com/actonlang/acton/pull/1365
[#1367]: https://github.com/actonlang/acton/pull/1367
[#1371]: https://github.com/actonlang/acton/pull/1371
[#1372]: https://github.com/actonlang/acton/pull/1372
[#1374]: https://github.com/actonlang/acton/pull/1374
[#1382]: https://github.com/actonlang/acton/pull/1382
[#1383]: https://github.com/actonlang/acton/pull/1383
[#1388]: https://github.com/actonlang/acton/pull/1388
[#1390]: https://github.com/actonlang/acton/pull/1390
[#1391]: https://github.com/actonlang/acton/pull/1391
[#1392]: https://github.com/actonlang/acton/pull/1392
[#1395]: https://github.com/actonlang/acton/pull/1395
[#1398]: https://github.com/actonlang/acton/pull/1398
[#1399]: https://github.com/actonlang/acton/pull/1399
[#1402]: https://github.com/actonlang/acton/pull/1402
[#1404]: https://github.com/actonlang/acton/pull/1404
[#1405]: https://github.com/actonlang/acton/pull/1405
[#1406]: https://github.com/actonlang/acton/pull/1406
[#1407]: https://github.com/actonlang/acton/pull/1407
[#1411]: https://github.com/actonlang/acton/pull/1411
[#1415]: https://github.com/actonlang/acton/pull/1415
[#1420]: https://github.com/actonlang/acton/pull/1420
[#1421]: https://github.com/actonlang/acton/pull/1421
[#1422]: https://github.com/actonlang/acton/pull/1422
[#1423]: https://github.com/actonlang/acton/pull/1423
[#1433]: https://github.com/actonlang/acton/pull/1433
[#1435]: https://github.com/actonlang/acton/pull/1435
[#1438]: https://github.com/actonlang/acton/pull/1438
[#1455]: https://github.com/actonlang/acton/pull/1455
[#1456]: https://github.com/actonlang/acton/pull/1456
[#1459]: https://github.com/actonlang/acton/pull/1459
[#1461]: https://github.com/actonlang/acton/pull/1461
[#1463]: https://github.com/actonlang/acton/pull/1463
[#1470]: https://github.com/actonlang/acton/pull/1470
[#1481]: https://github.com/actonlang/acton/pull/1481
[#1483]: https://github.com/actonlang/acton/pull/1483
[#1485]: https://github.com/actonlang/acton/pull/1485
[#1499]: https://github.com/actonlang/acton/pull/1499
[#1500]: https://github.com/actonlang/acton/pull/1500
[#1504]: https://github.com/actonlang/acton/pull/1504
[#1506]: https://github.com/actonlang/acton/pull/1506
[#1510]: https://github.com/actonlang/acton/pull/1510
[#1517]: https://github.com/actonlang/acton/pull/1517
[#1522]: https://github.com/actonlang/acton/pull/1522
[#1524]: https://github.com/actonlang/acton/pull/1524
[#1527]: https://github.com/actonlang/acton/pull/1527
[#1530]: https://github.com/actonlang/acton/pull/1530
[#1536]: https://github.com/actonlang/acton/pull/1536
[#1539]: https://github.com/actonlang/acton/pull/1539
[#1541]: https://github.com/actonlang/acton/pull/1541
[#1545]: https://github.com/actonlang/acton/pull/1545
[#1546]: https://github.com/actonlang/acton/pull/1546
[#1547]: https://github.com/actonlang/acton/pull/1547
[#1551]: https://github.com/actonlang/acton/pull/1551
[#1552]: https://github.com/actonlang/acton/pull/1552
[#1553]: https://github.com/actonlang/acton/pull/1553
[#1554]: https://github.com/actonlang/acton/pull/1554
[#1556]: https://github.com/actonlang/acton/pull/1556
[#1559]: https://github.com/actonlang/acton/pull/1559
[#1560]: https://github.com/actonlang/acton/pull/1560
[#1571]: https://github.com/actonlang/acton/pull/1571
[#1573]: https://github.com/actonlang/acton/pull/1573
[#1577]: https://github.com/actonlang/acton/pull/1577
[#1582]: https://github.com/actonlang/acton/pull/1582
[#1583]: https://github.com/actonlang/acton/pull/1583
[#1586]: https://github.com/actonlang/acton/pull/1586
[#1587]: https://github.com/actonlang/acton/pull/1587
[#1589]: https://github.com/actonlang/acton/pull/1589
[#1591]: https://github.com/actonlang/acton/pull/1591
[#1596]: https://github.com/actonlang/acton/pull/1596
[#1598]: https://github.com/actonlang/acton/pull/1598
[#1600]: https://github.com/actonlang/acton/pull/1600
[#1609]: https://github.com/actonlang/acton/pull/1609
[#1615]: https://github.com/actonlang/acton/pull/1615
[#1617]: https://github.com/actonlang/acton/pull/1617
[#1618]: https://github.com/actonlang/acton/pull/1618
[#1619]: https://github.com/actonlang/acton/pull/1619
[#1627]: https://github.com/actonlang/acton/pull/1627
[#1645]: https://github.com/actonlang/acton/pull/1645
[#1654]: https://github.com/actonlang/acton/pull/1654
[#1655]: https://github.com/actonlang/acton/pull/1655
[#1709]: https://github.com/actonlang/acton/pull/1709
[#1714]: https://github.com/actonlang/acton/pull/1714
[#1715]: https://github.com/actonlang/acton/pull/1715
[#1723]: https://github.com/actonlang/acton/pull/1723
[#1805]: https://github.com/actonlang/acton/pull/1805
[#2255]: https://github.com/actonlang/acton/pull/2255
[#2260]: https://github.com/actonlang/acton/pull/2260
[#2266]: https://github.com/actonlang/acton/pull/2266
[#2267]: https://github.com/actonlang/acton/pull/2267
[#2280]: https://github.com/actonlang/acton/pull/2280
[#2282]: https://github.com/actonlang/acton/pull/2282
[#2285]: https://github.com/actonlang/acton/pull/2285
[#2289]: https://github.com/actonlang/acton/pull/2289
[#2291]: https://github.com/actonlang/acton/pull/2291
[#2298]: https://github.com/actonlang/acton/pull/2298
[#2303]: https://github.com/actonlang/acton/pull/2303
[#2304]: https://github.com/actonlang/acton/pull/2304
[#2308]: https://github.com/actonlang/acton/pull/2308
[#2310]: https://github.com/actonlang/acton/pull/2310
[#2313]: https://github.com/actonlang/acton/pull/2313
[#2317]: https://github.com/actonlang/acton/pull/2317
[#2321]: https://github.com/actonlang/acton/pull/2321
[#2323]: https://github.com/actonlang/acton/pull/2323
[#2327]: https://github.com/actonlang/acton/pull/2327
[#2337]: https://github.com/actonlang/acton/pull/2337
[#2342]: https://github.com/actonlang/acton/pull/2342
[#2348]: https://github.com/actonlang/acton/pull/2348
[#2349]: https://github.com/actonlang/acton/pull/2349
[#2352]: https://github.com/actonlang/acton/pull/2352
[#2354]: https://github.com/actonlang/acton/pull/2354
[#2355]: https://github.com/actonlang/acton/pull/2355
[#2357]: https://github.com/actonlang/acton/pull/2357
[#2358]: https://github.com/actonlang/acton/pull/2358
[#2362]: https://github.com/actonlang/acton/pull/2362
[#2363]: https://github.com/actonlang/acton/pull/2363
[#2365]: https://github.com/actonlang/acton/pull/2365
[#2366]: https://github.com/actonlang/acton/pull/2366
[#2367]: https://github.com/actonlang/acton/pull/2367
[#2370]: https://github.com/actonlang/acton/pull/2370
[#2372]: https://github.com/actonlang/acton/pull/2372
[#2373]: https://github.com/actonlang/acton/pull/2373
[#2382]: https://github.com/actonlang/acton/pull/2382
[#2385]: https://github.com/actonlang/acton/pull/2385
[#2386]: https://github.com/actonlang/acton/pull/2386
[#2388]: https://github.com/actonlang/acton/pull/2388
[#2391]: https://github.com/actonlang/acton/pull/2391
[#2401]: https://github.com/actonlang/acton/pull/2401
[#2405]: https://github.com/actonlang/acton/pull/2405
[#2408]: https://github.com/actonlang/acton/pull/2408
[#2410]: https://github.com/actonlang/acton/pull/2410
[#2413]: https://github.com/actonlang/acton/pull/2413
[#2414]: https://github.com/actonlang/acton/pull/2414
[#2420]: https://github.com/actonlang/acton/pull/2420
[#2421]: https://github.com/actonlang/acton/pull/2421
[#2430]: https://github.com/actonlang/acton/pull/2430
[#2448]: https://github.com/actonlang/acton/pull/2448
[#2453]: https://github.com/actonlang/acton/pull/2453
[#2455]: https://github.com/actonlang/acton/pull/2455
[#2465]: https://github.com/actonlang/acton/pull/2465
[#2475]: https://github.com/actonlang/acton/pull/2475
[#2477]: https://github.com/actonlang/acton/pull/2477
[#2479]: https://github.com/actonlang/acton/pull/2479
[#2480]: https://github.com/actonlang/acton/pull/2480
[#2486]: https://github.com/actonlang/acton/pull/2486
[#2496]: https://github.com/actonlang/acton/pull/2496
[#2508]: https://github.com/actonlang/acton/pull/2508
[#2509]: https://github.com/actonlang/acton/pull/2509
[#2510]: https://github.com/actonlang/acton/pull/2510
[#2512]: https://github.com/actonlang/acton/pull/2512
[#2513]: https://github.com/actonlang/acton/pull/2513
[#2516]: https://github.com/actonlang/acton/pull/2516
[#2517]: https://github.com/actonlang/acton/pull/2517
[#2518]: https://github.com/actonlang/acton/pull/2518
[#2519]: https://github.com/actonlang/acton/pull/2519
[#2520]: https://github.com/actonlang/acton/pull/2520
[#2521]: https://github.com/actonlang/acton/pull/2521
[#2522]: https://github.com/actonlang/acton/pull/2522
[#2530]: https://github.com/actonlang/acton/pull/2530
[#2534]: https://github.com/actonlang/acton/pull/2534
[#2536]: https://github.com/actonlang/acton/pull/2536
[#2541]: https://github.com/actonlang/acton/pull/2541
[#2548]: https://github.com/actonlang/acton/pull/2548
[#2555]: https://github.com/actonlang/acton/pull/2555
[#2557]: https://github.com/actonlang/acton/pull/2557
[#2566]: https://github.com/actonlang/acton/pull/2566
[#2569]: https://github.com/actonlang/acton/pull/2569
[#2571]: https://github.com/actonlang/acton/pull/2571
[#2574]: https://github.com/actonlang/acton/pull/2574
[#2576]: https://github.com/actonlang/acton/pull/2576
[#2584]: https://github.com/actonlang/acton/pull/2584
[#2585]: https://github.com/actonlang/acton/pull/2585
[#2588]: https://github.com/actonlang/acton/pull/2588
[#2589]: https://github.com/actonlang/acton/pull/2589
[#2593]: https://github.com/actonlang/acton/pull/2593
[#2595]: https://github.com/actonlang/acton/pull/2595
[#2597]: https://github.com/actonlang/acton/pull/2597
[#2598]: https://github.com/actonlang/acton/pull/2598
[#2605]: https://github.com/actonlang/acton/pull/2605
[#2607]: https://github.com/actonlang/acton/pull/2607
[#2610]: https://github.com/actonlang/acton/pull/2610
[#2613]: https://github.com/actonlang/acton/pull/2613
[#2615]: https://github.com/actonlang/acton/pull/2615
[#2616]: https://github.com/actonlang/acton/pull/2616
[#2617]: https://github.com/actonlang/acton/pull/2617
[#2620]: https://github.com/actonlang/acton/pull/2620
[#2623]: https://github.com/actonlang/acton/pull/2623
[#2629]: https://github.com/actonlang/acton/pull/2629
[#2632]: https://github.com/actonlang/acton/pull/2632
[#2633]: https://github.com/actonlang/acton/pull/2633
[#2636]: https://github.com/actonlang/acton/pull/2636
[#2637]: https://github.com/actonlang/acton/pull/2637
[#2638]: https://github.com/actonlang/acton/pull/2638
[#2640]: https://github.com/actonlang/acton/pull/2640
[#2641]: https://github.com/actonlang/acton/pull/2641
[#2651]: https://github.com/actonlang/acton/pull/2651
[#2655]: https://github.com/actonlang/acton/pull/2655
[#2656]: https://github.com/actonlang/acton/pull/2656
[#2664]: https://github.com/actonlang/acton/pull/2664
[#2666]: https://github.com/actonlang/acton/pull/2666
[#2668]: https://github.com/actonlang/acton/pull/2668
[#2674]: https://github.com/actonlang/acton/pull/2674
[#2676]: https://github.com/actonlang/acton/pull/2676
[#2677]: https://github.com/actonlang/acton/pull/2677
[#2678]: https://github.com/actonlang/acton/pull/2678
[#2683]: https://github.com/actonlang/acton/pull/2683
[#2689]: https://github.com/actonlang/acton/pull/2689
[#2693]: https://github.com/actonlang/acton/pull/2693
[#2695]: https://github.com/actonlang/acton/pull/2695
[#2698]: https://github.com/actonlang/acton/pull/2698
[#2700]: https://github.com/actonlang/acton/pull/2700
[#2701]: https://github.com/actonlang/acton/pull/2701
[#2705]: https://github.com/actonlang/acton/pull/2705
[#2719]: https://github.com/actonlang/acton/pull/2719
[#2727]: https://github.com/actonlang/acton/pull/2727
[#2728]: https://github.com/actonlang/acton/pull/2728
[#2729]: https://github.com/actonlang/acton/pull/2729
[#2739]: https://github.com/actonlang/acton/pull/2739
[#2742]: https://github.com/actonlang/acton/pull/2742
[#2745]: https://github.com/actonlang/acton/pull/2745
[#2746]: https://github.com/actonlang/acton/pull/2746
[#2748]: https://github.com/actonlang/acton/pull/2748
[#2749]: https://github.com/actonlang/acton/pull/2749
[#2751]: https://github.com/actonlang/acton/pull/2751
[#2761]: https://github.com/actonlang/acton/pull/2761
[#2767]: https://github.com/actonlang/acton/pull/2767
[#2768]: https://github.com/actonlang/acton/pull/2768
[#2773]: https://github.com/actonlang/acton/pull/2773
[#2774]: https://github.com/actonlang/acton/pull/2774
[#2777]: https://github.com/actonlang/acton/pull/2777
[#2779]: https://github.com/actonlang/acton/pull/2779
[#2781]: https://github.com/actonlang/acton/pull/2781
[#2782]: https://github.com/actonlang/acton/pull/2782
[#2783]: https://github.com/actonlang/acton/pull/2783
[#2784]: https://github.com/actonlang/acton/pull/2784
[#2787]: https://github.com/actonlang/acton/pull/2787
[#2789]: https://github.com/actonlang/acton/pull/2789
[#2794]: https://github.com/actonlang/acton/pull/2794
[#2796]: https://github.com/actonlang/acton/pull/2796
[#2797]: https://github.com/actonlang/acton/pull/2797
[#2799]: https://github.com/actonlang/acton/pull/2799
[#2800]: https://github.com/actonlang/acton/pull/2800
[#2801]: https://github.com/actonlang/acton/pull/2801
[#2802]: https://github.com/actonlang/acton/pull/2802
[#2805]: https://github.com/actonlang/acton/pull/2805
[#2806]: https://github.com/actonlang/acton/pull/2806
[#2807]: https://github.com/actonlang/acton/pull/2807
[#2808]: https://github.com/actonlang/acton/pull/2808
[#2809]: https://github.com/actonlang/acton/pull/2809
[#2810]: https://github.com/actonlang/acton/pull/2810
[#2811]: https://github.com/actonlang/acton/pull/2811
[#2813]: https://github.com/actonlang/acton/pull/2813
[#2815]: https://github.com/actonlang/acton/pull/2815
[#2816]: https://github.com/actonlang/acton/pull/2816
[#2817]: https://github.com/actonlang/acton/pull/2817
[#2819]: https://github.com/actonlang/acton/pull/2819
[#2821]: https://github.com/actonlang/acton/pull/2821
[#2822]: https://github.com/actonlang/acton/pull/2822
[#2823]: https://github.com/actonlang/acton/pull/2823
[#2824]: https://github.com/actonlang/acton/pull/2824
[#2826]: https://github.com/actonlang/acton/pull/2826
[#2827]: https://github.com/actonlang/acton/pull/2827
[#2830]: https://github.com/actonlang/acton/pull/2830
[#2831]: https://github.com/actonlang/acton/pull/2831
[#2832]: https://github.com/actonlang/acton/pull/2832
[#2833]: https://github.com/actonlang/acton/pull/2833
[#2834]: https://github.com/actonlang/acton/pull/2834
[#2836]: https://github.com/actonlang/acton/pull/2836
[#2837]: https://github.com/actonlang/acton/pull/2837
[#2838]: https://github.com/actonlang/acton/pull/2838
[#2839]: https://github.com/actonlang/acton/pull/2839
[#2840]: https://github.com/actonlang/acton/pull/2840
[#2841]: https://github.com/actonlang/acton/pull/2841
[#2842]: https://github.com/actonlang/acton/pull/2842
[#2843]: https://github.com/actonlang/acton/pull/2843
[#2846]: https://github.com/actonlang/acton/pull/2846
[#2848]: https://github.com/actonlang/acton/pull/2848
[#2850]: https://github.com/actonlang/acton/pull/2850
[#2851]: https://github.com/actonlang/acton/pull/2851
[#2852]: https://github.com/actonlang/acton/pull/2852
[#2853]: https://github.com/actonlang/acton/pull/2853
[#2855]: https://github.com/actonlang/acton/pull/2855
[#2856]: https://github.com/actonlang/acton/pull/2856
[#2858]: https://github.com/actonlang/acton/pull/2858
[#2870]: https://github.com/actonlang/acton/pull/2870
[#2881]: https://github.com/actonlang/acton/pull/2881
[#2882]: https://github.com/actonlang/acton/pull/2882
[#2884]: https://github.com/actonlang/acton/pull/2884
[#2886]: https://github.com/actonlang/acton/pull/2886
[#2887]: https://github.com/actonlang/acton/pull/2887
[#2888]: https://github.com/actonlang/acton/pull/2888
[#2889]: https://github.com/actonlang/acton/pull/2889
[#2890]: https://github.com/actonlang/acton/pull/2890
[#2894]: https://github.com/actonlang/acton/pull/2894
[#2895]: https://github.com/actonlang/acton/pull/2895
[#2896]: https://github.com/actonlang/acton/pull/2896
[#2897]: https://github.com/actonlang/acton/pull/2897
[#2898]: https://github.com/actonlang/acton/pull/2898
[#2900]: https://github.com/actonlang/acton/pull/2900
[#2901]: https://github.com/actonlang/acton/pull/2901
[#2902]: https://github.com/actonlang/acton/pull/2902
[#2904]: https://github.com/actonlang/acton/pull/2904
[#2905]: https://github.com/actonlang/acton/pull/2905
[#2907]: https://github.com/actonlang/acton/pull/2907
[#2908]: https://github.com/actonlang/acton/pull/2908
[#2909]: https://github.com/actonlang/acton/pull/2909
[#2911]: https://github.com/actonlang/acton/pull/2911
[#2914]: https://github.com/actonlang/acton/pull/2914
[#2915]: https://github.com/actonlang/acton/pull/2915
[#2917]: https://github.com/actonlang/acton/pull/2917
[#2921]: https://github.com/actonlang/acton/pull/2921
[#2923]: https://github.com/actonlang/acton/pull/2923
[#2924]: https://github.com/actonlang/acton/pull/2924
[#2925]: https://github.com/actonlang/acton/pull/2925
[#2926]: https://github.com/actonlang/acton/pull/2926
[#2927]: https://github.com/actonlang/acton/pull/2927
[#2928]: https://github.com/actonlang/acton/pull/2928
[#2929]: https://github.com/actonlang/acton/pull/2929
[#2930]: https://github.com/actonlang/acton/pull/2930
[#2931]: https://github.com/actonlang/acton/pull/2931
[#2932]: https://github.com/actonlang/acton/pull/2932
[#2935]: https://github.com/actonlang/acton/pull/2935
[#2937]: https://github.com/actonlang/acton/pull/2937
[#2938]: https://github.com/actonlang/acton/pull/2938
[#2939]: https://github.com/actonlang/acton/pull/2939
[#2941]: https://github.com/actonlang/acton/pull/2941
[#2943]: https://github.com/actonlang/acton/pull/2943
[#2944]: https://github.com/actonlang/acton/pull/2944
[#2945]: https://github.com/actonlang/acton/pull/2945
[#2946]: https://github.com/actonlang/acton/pull/2946
[#2948]: https://github.com/actonlang/acton/pull/2948
[#2949]: https://github.com/actonlang/acton/pull/2949
[#2952]: https://github.com/actonlang/acton/pull/2952
[#2956]: https://github.com/actonlang/acton/pull/2956
[#2957]: https://github.com/actonlang/acton/pull/2957
[#2959]: https://github.com/actonlang/acton/pull/2959
[#2963]: https://github.com/actonlang/acton/pull/2963
[#2964]: https://github.com/actonlang/acton/pull/2964
[#2970]: https://github.com/actonlang/acton/pull/2970
[#2972]: https://github.com/actonlang/acton/pull/2972
[#2974]: https://github.com/actonlang/acton/pull/2974
[#2976]: https://github.com/actonlang/acton/pull/2976
[#2978]: https://github.com/actonlang/acton/pull/2978
[#2981]: https://github.com/actonlang/acton/pull/2981
[#2982]: https://github.com/actonlang/acton/pull/2982
[#2986]: https://github.com/actonlang/acton/pull/2986
[#2987]: https://github.com/actonlang/acton/pull/2987
[#2988]: https://github.com/actonlang/acton/pull/2988
[#2989]: https://github.com/actonlang/acton/pull/2989
[#2992]: https://github.com/actonlang/acton/pull/2992
[#2993]: https://github.com/actonlang/acton/pull/2993
[#2994]: https://github.com/actonlang/acton/pull/2994
[#2995]: https://github.com/actonlang/acton/pull/2995
[#2996]: https://github.com/actonlang/acton/pull/2996
[#2997]: https://github.com/actonlang/acton/pull/2997
[#2998]: https://github.com/actonlang/acton/pull/2998
[#2999]: https://github.com/actonlang/acton/pull/2999
[#3000]: https://github.com/actonlang/acton/pull/3000
[#3001]: https://github.com/actonlang/acton/pull/3001
[#3002]: https://github.com/actonlang/acton/pull/3002
[#3004]: https://github.com/actonlang/acton/pull/3004
[#3005]: https://github.com/actonlang/acton/pull/3005
[#3007]: https://github.com/actonlang/acton/pull/3007
[#3008]: https://github.com/actonlang/acton/pull/3008
[#3009]: https://github.com/actonlang/acton/pull/3009
[#3011]: https://github.com/actonlang/acton/pull/3011
[#3014]: https://github.com/actonlang/acton/pull/3014
[#3015]: https://github.com/actonlang/acton/pull/3015
[#3017]: https://github.com/actonlang/acton/pull/3017
[#3019]: https://github.com/actonlang/acton/pull/3019
[#3023]: https://github.com/actonlang/acton/pull/3023
[#3024]: https://github.com/actonlang/acton/pull/3024
[#3026]: https://github.com/actonlang/acton/pull/3026
[#3027]: https://github.com/actonlang/acton/pull/3027
[#3029]: https://github.com/actonlang/acton/pull/3029
[#3030]: https://github.com/actonlang/acton/pull/3030
[#3031]: https://github.com/actonlang/acton/pull/3031
[#3034]: https://github.com/actonlang/acton/pull/3034
[#3037]: https://github.com/actonlang/acton/pull/3037
[#3038]: https://github.com/actonlang/acton/pull/3038
[#3041]: https://github.com/actonlang/acton/pull/3041
[#3043]: https://github.com/actonlang/acton/pull/3043
[#3044]: https://github.com/actonlang/acton/pull/3044
[#3047]: https://github.com/actonlang/acton/pull/3047
[#3049]: https://github.com/actonlang/acton/pull/3049
[#3050]: https://github.com/actonlang/acton/pull/3050
[#3052]: https://github.com/actonlang/acton/pull/3052
[#3053]: https://github.com/actonlang/acton/pull/3053
[#3055]: https://github.com/actonlang/acton/pull/3055
[#3057]: https://github.com/actonlang/acton/pull/3057
[#3060]: https://github.com/actonlang/acton/pull/3060
[#3061]: https://github.com/actonlang/acton/pull/3061
[#3065]: https://github.com/actonlang/acton/pull/3065
[#3066]: https://github.com/actonlang/acton/pull/3066
[#3067]: https://github.com/actonlang/acton/pull/3067
[#3068]: https://github.com/actonlang/acton/pull/3068
[#3069]: https://github.com/actonlang/acton/pull/3069
[#3070]: https://github.com/actonlang/acton/pull/3070
[#3073]: https://github.com/actonlang/acton/pull/3073
[#3075]: https://github.com/actonlang/acton/pull/3075
[#3077]: https://github.com/actonlang/acton/pull/3077
[#3084]: https://github.com/actonlang/acton/pull/3084
[#3085]: https://github.com/actonlang/acton/pull/3085
[#3086]: https://github.com/actonlang/acton/pull/3086
[#3088]: https://github.com/actonlang/acton/pull/3088
[#3089]: https://github.com/actonlang/acton/pull/3089
[#3091]: https://github.com/actonlang/acton/pull/3091
[#3092]: https://github.com/actonlang/acton/pull/3092
[#3093]: https://github.com/actonlang/acton/pull/3093
[#3094]: https://github.com/actonlang/acton/pull/3094
[#3096]: https://github.com/actonlang/acton/pull/3096
[#3097]: https://github.com/actonlang/acton/pull/3097
[#3098]: https://github.com/actonlang/acton/pull/3098
[#3099]: https://github.com/actonlang/acton/pull/3099
[#3103]: https://github.com/actonlang/acton/pull/3103
[#3104]: https://github.com/actonlang/acton/pull/3104
[#3105]: https://github.com/actonlang/acton/pull/3105
[#3106]: https://github.com/actonlang/acton/pull/3106
[#3107]: https://github.com/actonlang/acton/pull/3107
[#3109]: https://github.com/actonlang/acton/pull/3109
[#3110]: https://github.com/actonlang/acton/pull/3110
[#3111]: https://github.com/actonlang/acton/pull/3111
[#3112]: https://github.com/actonlang/acton/pull/3112
[#3113]: https://github.com/actonlang/acton/pull/3113
[#3114]: https://github.com/actonlang/acton/pull/3114
[#3115]: https://github.com/actonlang/acton/pull/3115
[#3117]: https://github.com/actonlang/acton/pull/3117
[#3118]: https://github.com/actonlang/acton/pull/3118
[#3120]: https://github.com/actonlang/acton/pull/3120
[#3121]: https://github.com/actonlang/acton/pull/3121
[#3122]: https://github.com/actonlang/acton/pull/3122
[#3124]: https://github.com/actonlang/acton/pull/3124
[#3125]: https://github.com/actonlang/acton/pull/3125
[#3126]: https://github.com/actonlang/acton/pull/3126
[#3127]: https://github.com/actonlang/acton/pull/3127
[#3128]: https://github.com/actonlang/acton/pull/3128
[#3130]: https://github.com/actonlang/acton/pull/3130
[#3131]: https://github.com/actonlang/acton/pull/3131
[#3133]: https://github.com/actonlang/acton/pull/3133
[#3134]: https://github.com/actonlang/acton/pull/3134
[#3135]: https://github.com/actonlang/acton/pull/3135
[#3137]: https://github.com/actonlang/acton/pull/3137
[#3138]: https://github.com/actonlang/acton/pull/3138
[#3139]: https://github.com/actonlang/acton/pull/3139
[#3140]: https://github.com/actonlang/acton/pull/3140
[#3141]: https://github.com/actonlang/acton/pull/3141
[#3142]: https://github.com/actonlang/acton/pull/3142
[#3143]: https://github.com/actonlang/acton/pull/3143
[#3144]: https://github.com/actonlang/acton/pull/3144
[#3145]: https://github.com/actonlang/acton/pull/3145
[#3146]: https://github.com/actonlang/acton/pull/3146
[#3152]: https://github.com/actonlang/acton/pull/3152
[#3153]: https://github.com/actonlang/acton/pull/3153
[#3155]: https://github.com/actonlang/acton/pull/3155
[#3156]: https://github.com/actonlang/acton/pull/3156
[#3157]: https://github.com/actonlang/acton/pull/3157
[#3158]: https://github.com/actonlang/acton/pull/3158
[#3159]: https://github.com/actonlang/acton/pull/3159
[#3160]: https://github.com/actonlang/acton/pull/3160
[#3161]: https://github.com/actonlang/acton/pull/3161
[#3162]: https://github.com/actonlang/acton/pull/3162
[#3163]: https://github.com/actonlang/acton/pull/3163
[#3164]: https://github.com/actonlang/acton/pull/3164
[#3165]: https://github.com/actonlang/acton/pull/3165
[#3166]: https://github.com/actonlang/acton/pull/3166
[#3167]: https://github.com/actonlang/acton/pull/3167
[#3168]: https://github.com/actonlang/acton/pull/3168
[#3170]: https://github.com/actonlang/acton/pull/3170
[#3171]: https://github.com/actonlang/acton/pull/3171
[#3172]: https://github.com/actonlang/acton/pull/3172
[#3173]: https://github.com/actonlang/acton/pull/3173
[#3174]: https://github.com/actonlang/acton/pull/3174
[#3175]: https://github.com/actonlang/acton/pull/3175
[#3177]: https://github.com/actonlang/acton/pull/3177
[#3179]: https://github.com/actonlang/acton/pull/3179
[#3180]: https://github.com/actonlang/acton/pull/3180
[#3182]: https://github.com/actonlang/acton/pull/3182
[#3183]: https://github.com/actonlang/acton/pull/3183
[#3184]: https://github.com/actonlang/acton/pull/3184
[#3185]: https://github.com/actonlang/acton/pull/3185
[#3186]: https://github.com/actonlang/acton/pull/3186
[#3188]: https://github.com/actonlang/acton/pull/3188
[#3189]: https://github.com/actonlang/acton/pull/3189
[#3190]: https://github.com/actonlang/acton/pull/3190
[#3191]: https://github.com/actonlang/acton/pull/3191
[#3192]: https://github.com/actonlang/acton/pull/3192
[#3193]: https://github.com/actonlang/acton/pull/3193
[#3194]: https://github.com/actonlang/acton/pull/3194
[#3196]: https://github.com/actonlang/acton/pull/3196
[#3198]: https://github.com/actonlang/acton/pull/3198
[#3199]: https://github.com/actonlang/acton/pull/3199
[#3200]: https://github.com/actonlang/acton/pull/3200
[#3202]: https://github.com/actonlang/acton/pull/3202
[#3203]: https://github.com/actonlang/acton/pull/3203
[#3204]: https://github.com/actonlang/acton/pull/3204
[#3205]: https://github.com/actonlang/acton/pull/3205
[#3206]: https://github.com/actonlang/acton/pull/3206
[#3207]: https://github.com/actonlang/acton/pull/3207
[#3208]: https://github.com/actonlang/acton/pull/3208
[#3209]: https://github.com/actonlang/acton/pull/3209
[#3210]: https://github.com/actonlang/acton/pull/3210
[#3211]: https://github.com/actonlang/acton/pull/3211
[#3212]: https://github.com/actonlang/acton/pull/3212
[#3214]: https://github.com/actonlang/acton/pull/3214
[#3215]: https://github.com/actonlang/acton/pull/3215
[#3216]: https://github.com/actonlang/acton/pull/3216
[#3217]: https://github.com/actonlang/acton/pull/3217
[#3218]: https://github.com/actonlang/acton/pull/3218
[#3219]: https://github.com/actonlang/acton/pull/3219
[#3220]: https://github.com/actonlang/acton/pull/3220
[#3221]: https://github.com/actonlang/acton/pull/3221
[#3222]: https://github.com/actonlang/acton/pull/3222
[#3223]: https://github.com/actonlang/acton/pull/3223
[#3224]: https://github.com/actonlang/acton/pull/3224
[#3226]: https://github.com/actonlang/acton/pull/3226
[#3229]: https://github.com/actonlang/acton/pull/3229
[#3230]: https://github.com/actonlang/acton/pull/3230
[#3231]: https://github.com/actonlang/acton/pull/3231
[#3232]: https://github.com/actonlang/acton/pull/3232
[#3233]: https://github.com/actonlang/acton/pull/3233
[#3234]: https://github.com/actonlang/acton/pull/3234
[#3236]: https://github.com/actonlang/acton/pull/3236
[#3240]: https://github.com/actonlang/acton/pull/3240
[#3241]: https://github.com/actonlang/acton/pull/3241
[#3242]: https://github.com/actonlang/acton/pull/3242
[#3243]: https://github.com/actonlang/acton/pull/3243
[#3244]: https://github.com/actonlang/acton/pull/3244
[#3245]: https://github.com/actonlang/acton/pull/3245
[#3246]: https://github.com/actonlang/acton/pull/3246
[#3247]: https://github.com/actonlang/acton/pull/3247
[#3248]: https://github.com/actonlang/acton/pull/3248
[#3249]: https://github.com/actonlang/acton/pull/3249
[#3250]: https://github.com/actonlang/acton/pull/3250
[#3251]: https://github.com/actonlang/acton/pull/3251
[#3253]: https://github.com/actonlang/acton/pull/3253
[#3254]: https://github.com/actonlang/acton/pull/3254
[#3255]: https://github.com/actonlang/acton/pull/3255
[#3257]: https://github.com/actonlang/acton/pull/3257
[#3258]: https://github.com/actonlang/acton/pull/3258
[#3259]: https://github.com/actonlang/acton/pull/3259
[#3260]: https://github.com/actonlang/acton/pull/3260
[#3261]: https://github.com/actonlang/acton/pull/3261
[#3262]: https://github.com/actonlang/acton/pull/3262
[#3263]: https://github.com/actonlang/acton/pull/3263
[#3264]: https://github.com/actonlang/acton/pull/3264
[#3265]: https://github.com/actonlang/acton/pull/3265
[#3266]: https://github.com/actonlang/acton/pull/3266
[#3267]: https://github.com/actonlang/acton/pull/3267
[#3268]: https://github.com/actonlang/acton/pull/3268
[#3269]: https://github.com/actonlang/acton/pull/3269
[#3270]: https://github.com/actonlang/acton/pull/3270
[#3271]: https://github.com/actonlang/acton/pull/3271
[#3272]: https://github.com/actonlang/acton/pull/3272
[#3273]: https://github.com/actonlang/acton/pull/3273
[#3274]: https://github.com/actonlang/acton/pull/3274
[#3275]: https://github.com/actonlang/acton/pull/3275
[#3276]: https://github.com/actonlang/acton/pull/3276
[#3277]: https://github.com/actonlang/acton/pull/3277
[#3278]: https://github.com/actonlang/acton/pull/3278
[#3279]: https://github.com/actonlang/acton/pull/3279
[#3281]: https://github.com/actonlang/acton/pull/3281
[#3282]: https://github.com/actonlang/acton/pull/3282
[#3283]: https://github.com/actonlang/acton/pull/3283
[#3284]: https://github.com/actonlang/acton/pull/3284
[#3285]: https://github.com/actonlang/acton/pull/3285
[#3286]: https://github.com/actonlang/acton/pull/3286
[#3287]: https://github.com/actonlang/acton/pull/3287
[#3289]: https://github.com/actonlang/acton/pull/3289
[#3290]: https://github.com/actonlang/acton/pull/3290
[#3291]: https://github.com/actonlang/acton/pull/3291
[#3292]: https://github.com/actonlang/acton/pull/3292
[#3293]: https://github.com/actonlang/acton/pull/3293
[#3294]: https://github.com/actonlang/acton/pull/3294
[#3295]: https://github.com/actonlang/acton/pull/3295
[#3296]: https://github.com/actonlang/acton/pull/3296
[#3297]: https://github.com/actonlang/acton/pull/3297
[#3298]: https://github.com/actonlang/acton/pull/3298
[#3299]: https://github.com/actonlang/acton/pull/3299
[#3300]: https://github.com/actonlang/acton/pull/3300
[#3301]: https://github.com/actonlang/acton/pull/3301
[#3302]: https://github.com/actonlang/acton/pull/3302
[#3303]: https://github.com/actonlang/acton/pull/3303
[#3304]: https://github.com/actonlang/acton/pull/3304
[#3305]: https://github.com/actonlang/acton/pull/3305
[#3306]: https://github.com/actonlang/acton/pull/3306
[#3307]: https://github.com/actonlang/acton/pull/3307
[#3308]: https://github.com/actonlang/acton/pull/3308
[#3309]: https://github.com/actonlang/acton/pull/3309
[#3311]: https://github.com/actonlang/acton/pull/3311
[#3312]: https://github.com/actonlang/acton/pull/3312
[#3314]: https://github.com/actonlang/acton/pull/3314
[#3315]: https://github.com/actonlang/acton/pull/3315
[#3316]: https://github.com/actonlang/acton/pull/3316
[#3317]: https://github.com/actonlang/acton/pull/3317
[#3318]: https://github.com/actonlang/acton/pull/3318
[#3319]: https://github.com/actonlang/acton/pull/3319
[#3320]: https://github.com/actonlang/acton/pull/3320
[#3321]: https://github.com/actonlang/acton/pull/3321
[#3323]: https://github.com/actonlang/acton/pull/3323
[#3324]: https://github.com/actonlang/acton/pull/3324
[#3325]: https://github.com/actonlang/acton/pull/3325
[#3326]: https://github.com/actonlang/acton/pull/3326
[#3328]: https://github.com/actonlang/acton/pull/3328
[#3329]: https://github.com/actonlang/acton/pull/3329
[#3330]: https://github.com/actonlang/acton/pull/3330
[#3331]: https://github.com/actonlang/acton/pull/3331
[#3332]: https://github.com/actonlang/acton/pull/3332
[#3333]: https://github.com/actonlang/acton/pull/3333
[#3335]: https://github.com/actonlang/acton/pull/3335
[#3336]: https://github.com/actonlang/acton/pull/3336
[#3337]: https://github.com/actonlang/acton/pull/3337
[#3338]: https://github.com/actonlang/acton/pull/3338
[#3339]: https://github.com/actonlang/acton/pull/3339
[#3340]: https://github.com/actonlang/acton/pull/3340
[#3341]: https://github.com/actonlang/acton/pull/3341
[#3342]: https://github.com/actonlang/acton/pull/3342
[#3343]: https://github.com/actonlang/acton/pull/3343
[#3344]: https://github.com/actonlang/acton/pull/3344
[#3345]: https://github.com/actonlang/acton/pull/3345
[#3346]: https://github.com/actonlang/acton/pull/3346
[#3347]: https://github.com/actonlang/acton/pull/3347
[#3348]: https://github.com/actonlang/acton/pull/3348
[#3349]: https://github.com/actonlang/acton/pull/3349
[#3350]: https://github.com/actonlang/acton/pull/3350
[#3351]: https://github.com/actonlang/acton/pull/3351
[#3352]: https://github.com/actonlang/acton/pull/3352
[#3353]: https://github.com/actonlang/acton/pull/3353
[#3354]: https://github.com/actonlang/acton/pull/3354
[#3355]: https://github.com/actonlang/acton/pull/3355
[#3356]: https://github.com/actonlang/acton/pull/3356
[#3361]: https://github.com/actonlang/acton/pull/3361
[#3362]: https://github.com/actonlang/acton/pull/3362
[#3363]: https://github.com/actonlang/acton/pull/3363
[#3364]: https://github.com/actonlang/acton/pull/3364
[#3365]: https://github.com/actonlang/acton/pull/3365
[#3366]: https://github.com/actonlang/acton/pull/3366
[#3367]: https://github.com/actonlang/acton/pull/3367
[#3370]: https://github.com/actonlang/acton/pull/3370
[#3371]: https://github.com/actonlang/acton/pull/3371
[#3372]: https://github.com/actonlang/acton/pull/3372
[#3373]: https://github.com/actonlang/acton/pull/3373
[#3374]: https://github.com/actonlang/acton/pull/3374
[#3375]: https://github.com/actonlang/acton/pull/3375
[#3376]: https://github.com/actonlang/acton/pull/3376
[#3378]: https://github.com/actonlang/acton/pull/3378
[#3380]: https://github.com/actonlang/acton/pull/3380
[#3381]: https://github.com/actonlang/acton/pull/3381
[#3382]: https://github.com/actonlang/acton/pull/3382
[#3383]: https://github.com/actonlang/acton/pull/3383
[#3384]: https://github.com/actonlang/acton/pull/3384
[#3385]: https://github.com/actonlang/acton/pull/3385
[#3388]: https://github.com/actonlang/acton/pull/3388
[#3390]: https://github.com/actonlang/acton/pull/3390
[#3391]: https://github.com/actonlang/acton/pull/3391
[#3392]: https://github.com/actonlang/acton/pull/3392
[#3394]: https://github.com/actonlang/acton/pull/3394
[#3395]: https://github.com/actonlang/acton/pull/3395
[#3396]: https://github.com/actonlang/acton/pull/3396
[#3398]: https://github.com/actonlang/acton/pull/3398
[#3399]: https://github.com/actonlang/acton/pull/3399
[#3400]: https://github.com/actonlang/acton/pull/3400
[#3402]: https://github.com/actonlang/acton/pull/3402
[#3403]: https://github.com/actonlang/acton/pull/3403
[#3404]: https://github.com/actonlang/acton/pull/3404
[#3406]: https://github.com/actonlang/acton/pull/3406
[#3407]: https://github.com/actonlang/acton/pull/3407
[#3408]: https://github.com/actonlang/acton/pull/3408
[#3409]: https://github.com/actonlang/acton/pull/3409
[#3410]: https://github.com/actonlang/acton/pull/3410
[#3411]: https://github.com/actonlang/acton/pull/3411
[#3412]: https://github.com/actonlang/acton/pull/3412
[#3413]: https://github.com/actonlang/acton/pull/3413
[#3414]: https://github.com/actonlang/acton/pull/3414
[#3415]: https://github.com/actonlang/acton/pull/3415
[#3416]: https://github.com/actonlang/acton/pull/3416
[#3417]: https://github.com/actonlang/acton/pull/3417
[#3418]: https://github.com/actonlang/acton/pull/3418
[#3419]: https://github.com/actonlang/acton/pull/3419
[#3420]: https://github.com/actonlang/acton/pull/3420
[#3421]: https://github.com/actonlang/acton/pull/3421
[#3422]: https://github.com/actonlang/acton/pull/3422
[#3424]: https://github.com/actonlang/acton/pull/3424
[#3426]: https://github.com/actonlang/acton/pull/3426
[#3429]: https://github.com/actonlang/acton/pull/3429
[#3430]: https://github.com/actonlang/acton/pull/3430
[#3431]: https://github.com/actonlang/acton/pull/3431
[#3432]: https://github.com/actonlang/acton/pull/3432
[#3434]: https://github.com/actonlang/acton/pull/3434
[#3435]: https://github.com/actonlang/acton/pull/3435
[#3436]: https://github.com/actonlang/acton/pull/3436
[#3437]: https://github.com/actonlang/acton/pull/3437
[#3438]: https://github.com/actonlang/acton/pull/3438
[#3439]: https://github.com/actonlang/acton/pull/3439
[#3440]: https://github.com/actonlang/acton/pull/3440
[#3441]: https://github.com/actonlang/acton/pull/3441
[#3442]: https://github.com/actonlang/acton/pull/3442
[#3443]: https://github.com/actonlang/acton/pull/3443
[#3444]: https://github.com/actonlang/acton/pull/3444
[#3445]: https://github.com/actonlang/acton/pull/3445
[#3446]: https://github.com/actonlang/acton/pull/3446
[#3447]: https://github.com/actonlang/acton/pull/3447
[#3448]: https://github.com/actonlang/acton/pull/3448
[#3449]: https://github.com/actonlang/acton/pull/3449
[#3450]: https://github.com/actonlang/acton/pull/3450
[#3451]: https://github.com/actonlang/acton/pull/3451
[#3452]: https://github.com/actonlang/acton/pull/3452
[#3454]: https://github.com/actonlang/acton/pull/3454
[#3455]: https://github.com/actonlang/acton/pull/3455
[#3456]: https://github.com/actonlang/acton/pull/3456
[#3457]: https://github.com/actonlang/acton/pull/3457
[#3458]: https://github.com/actonlang/acton/pull/3458
[#3459]: https://github.com/actonlang/acton/pull/3459
[#3461]: https://github.com/actonlang/acton/pull/3461
[#3462]: https://github.com/actonlang/acton/pull/3462
[#3463]: https://github.com/actonlang/acton/pull/3463
[#3466]: https://github.com/actonlang/acton/pull/3466
[#3467]: https://github.com/actonlang/acton/pull/3467
[#3468]: https://github.com/actonlang/acton/pull/3468
[#3469]: https://github.com/actonlang/acton/pull/3469
[#3470]: https://github.com/actonlang/acton/pull/3470
[#3471]: https://github.com/actonlang/acton/pull/3471
[#3474]: https://github.com/actonlang/acton/pull/3474
[#3475]: https://github.com/actonlang/acton/pull/3475
[#3477]: https://github.com/actonlang/acton/pull/3477
[#3478]: https://github.com/actonlang/acton/pull/3478
[#3481]: https://github.com/actonlang/acton/pull/3481
[#3483]: https://github.com/actonlang/acton/pull/3483
[#3484]: https://github.com/actonlang/acton/pull/3484
[#3485]: https://github.com/actonlang/acton/pull/3485
[#3487]: https://github.com/actonlang/acton/pull/3487
[#3488]: https://github.com/actonlang/acton/pull/3488
[#3490]: https://github.com/actonlang/acton/pull/3490
[#3491]: https://github.com/actonlang/acton/pull/3491
[#3492]: https://github.com/actonlang/acton/pull/3492
[#3493]: https://github.com/actonlang/acton/pull/3493
[#3494]: https://github.com/actonlang/acton/pull/3494
[#3495]: https://github.com/actonlang/acton/pull/3495
[#3496]: https://github.com/actonlang/acton/pull/3496
[#3497]: https://github.com/actonlang/acton/pull/3497
[#3498]: https://github.com/actonlang/acton/pull/3498
[#3501]: https://github.com/actonlang/acton/pull/3501
[#3502]: https://github.com/actonlang/acton/pull/3502
[#3504]: https://github.com/actonlang/acton/pull/3504
[#3505]: https://github.com/actonlang/acton/pull/3505
[#3506]: https://github.com/actonlang/acton/pull/3506
[#3508]: https://github.com/actonlang/acton/pull/3508
[#3509]: https://github.com/actonlang/acton/pull/3509
[#3510]: https://github.com/actonlang/acton/pull/3510
[#3511]: https://github.com/actonlang/acton/pull/3511
[#3512]: https://github.com/actonlang/acton/pull/3512
[#3513]: https://github.com/actonlang/acton/pull/3513
[#3514]: https://github.com/actonlang/acton/pull/3514
[#3515]: https://github.com/actonlang/acton/pull/3515
[#3516]: https://github.com/actonlang/acton/pull/3516
[#3517]: https://github.com/actonlang/acton/pull/3517
[#3518]: https://github.com/actonlang/acton/pull/3518
[#3519]: https://github.com/actonlang/acton/pull/3519
[#3520]: https://github.com/actonlang/acton/pull/3520
[#3522]: https://github.com/actonlang/acton/pull/3522
[#3523]: https://github.com/actonlang/acton/pull/3523
[#3524]: https://github.com/actonlang/acton/pull/3524
[#3525]: https://github.com/actonlang/acton/pull/3525
[#3526]: https://github.com/actonlang/acton/pull/3526
[#3527]: https://github.com/actonlang/acton/pull/3527
[#3528]: https://github.com/actonlang/acton/pull/3528
[#3529]: https://github.com/actonlang/acton/pull/3529
[#3530]: https://github.com/actonlang/acton/pull/3530
[#3531]: https://github.com/actonlang/acton/pull/3531
[#3533]: https://github.com/actonlang/acton/pull/3533
[#3534]: https://github.com/actonlang/acton/pull/3534
[#3535]: https://github.com/actonlang/acton/pull/3535
[#3536]: https://github.com/actonlang/acton/pull/3536
[#3537]: https://github.com/actonlang/acton/pull/3537
[#3538]: https://github.com/actonlang/acton/pull/3538
[#3539]: https://github.com/actonlang/acton/pull/3539
[#3540]: https://github.com/actonlang/acton/pull/3540
[#3541]: https://github.com/actonlang/acton/pull/3541
[#3542]: https://github.com/actonlang/acton/pull/3542
[#3543]: https://github.com/actonlang/acton/pull/3543
[#3544]: https://github.com/actonlang/acton/pull/3544
[#3545]: https://github.com/actonlang/acton/pull/3545
[#3546]: https://github.com/actonlang/acton/pull/3546
[#3547]: https://github.com/actonlang/acton/pull/3547
[#3548]: https://github.com/actonlang/acton/pull/3548
[#3549]: https://github.com/actonlang/acton/pull/3549
[#3550]: https://github.com/actonlang/acton/pull/3550
[#3551]: https://github.com/actonlang/acton/pull/3551
[#3552]: https://github.com/actonlang/acton/pull/3552
[#3553]: https://github.com/actonlang/acton/pull/3553
[#3554]: https://github.com/actonlang/acton/pull/3554
[#3555]: https://github.com/actonlang/acton/pull/3555
[#3557]: https://github.com/actonlang/acton/pull/3557
[#3558]: https://github.com/actonlang/acton/pull/3558
[#3559]: https://github.com/actonlang/acton/pull/3559
[#3560]: https://github.com/actonlang/acton/pull/3560
[#3561]: https://github.com/actonlang/acton/pull/3561
[#3562]: https://github.com/actonlang/acton/pull/3562
[#3563]: https://github.com/actonlang/acton/pull/3563
[#3564]: https://github.com/actonlang/acton/pull/3564
[#3566]: https://github.com/actonlang/acton/pull/3566
[#3567]: https://github.com/actonlang/acton/pull/3567
[#3568]: https://github.com/actonlang/acton/pull/3568
[#3570]: https://github.com/actonlang/acton/pull/3570
[#3571]: https://github.com/actonlang/acton/pull/3571
[#3574]: https://github.com/actonlang/acton/pull/3574
[#3575]: https://github.com/actonlang/acton/pull/3575
[#3576]: https://github.com/actonlang/acton/pull/3576
[#3577]: https://github.com/actonlang/acton/pull/3577
[#3578]: https://github.com/actonlang/acton/pull/3578
[#3579]: https://github.com/actonlang/acton/pull/3579
[#3580]: https://github.com/actonlang/acton/pull/3580
[#3581]: https://github.com/actonlang/acton/pull/3581
[#3583]: https://github.com/actonlang/acton/pull/3583
[#3584]: https://github.com/actonlang/acton/pull/3584
[#3585]: https://github.com/actonlang/acton/pull/3585
[#3586]: https://github.com/actonlang/acton/pull/3586
[#3587]: https://github.com/actonlang/acton/pull/3587
[#3588]: https://github.com/actonlang/acton/pull/3588
[#3589]: https://github.com/actonlang/acton/pull/3589
[#3590]: https://github.com/actonlang/acton/pull/3590
[#3591]: https://github.com/actonlang/acton/pull/3591
[#3592]: https://github.com/actonlang/acton/pull/3592
[#3594]: https://github.com/actonlang/acton/pull/3594
[#3595]: https://github.com/actonlang/acton/pull/3595
[#3596]: https://github.com/actonlang/acton/pull/3596
[#3597]: https://github.com/actonlang/acton/pull/3597
[#3598]: https://github.com/actonlang/acton/pull/3598
[#3599]: https://github.com/actonlang/acton/pull/3599
[#3600]: https://github.com/actonlang/acton/pull/3600
[#3601]: https://github.com/actonlang/acton/pull/3601
[#3602]: https://github.com/actonlang/acton/pull/3602
[#3603]: https://github.com/actonlang/acton/pull/3603
[#3604]: https://github.com/actonlang/acton/pull/3604
[#3605]: https://github.com/actonlang/acton/pull/3605
[#3607]: https://github.com/actonlang/acton/pull/3607
[#3609]: https://github.com/actonlang/acton/pull/3609
[#3610]: https://github.com/actonlang/acton/pull/3610
[#3611]: https://github.com/actonlang/acton/pull/3611
[#3613]: https://github.com/actonlang/acton/pull/3613
[#3614]: https://github.com/actonlang/acton/pull/3614
[#3616]: https://github.com/actonlang/acton/pull/3616
[#3617]: https://github.com/actonlang/acton/pull/3617
[#3618]: https://github.com/actonlang/acton/pull/3618
[#3619]: https://github.com/actonlang/acton/pull/3619
[#3620]: https://github.com/actonlang/acton/pull/3620
[#3621]: https://github.com/actonlang/acton/pull/3621
[#3623]: https://github.com/actonlang/acton/pull/3623
[#3624]: https://github.com/actonlang/acton/pull/3624
[#3625]: https://github.com/actonlang/acton/pull/3625
[#3626]: https://github.com/actonlang/acton/pull/3626
[#3627]: https://github.com/actonlang/acton/pull/3627


[0.3.0]: https://github.com/actonlang/acton/releases/tag/v0.3.0
[0.4.0]: https://github.com/actonlang/acton/compare/v0.3.0...v0.4.0
[0.4.1]: https://github.com/actonlang/acton/compare/v0.4.0...v0.4.1
[0.4.2]: https://github.com/actonlang/acton/compare/v0.4.1...v0.4.2
[0.5.0]: https://github.com/actonlang/acton/compare/v0.4.2...v0.5.0
[0.5.1]: https://github.com/actonlang/acton/compare/v0.5.0...v0.5.1
[0.5.2]: https://github.com/actonlang/acton/compare/v0.5.1...v0.5.2
[0.5.3]: https://github.com/actonlang/acton/compare/v0.5.2...v0.5.3
[0.6.0]: https://github.com/actonlang/acton/compare/v0.5.3...v0.6.0
[0.6.1]: https://github.com/actonlang/acton/compare/v0.6.0...v0.6.1
[0.6.2]: https://github.com/actonlang/acton/compare/v0.6.1...v0.6.2
[0.6.3]: https://github.com/actonlang/acton/compare/v0.6.2...v0.6.3
[0.6.4]: https://github.com/actonlang/acton/compare/v0.6.3...v0.6.4
[0.7.0]: https://github.com/actonlang/acton/compare/v0.6.4...v0.7.0
[0.7.1]: https://github.com/actonlang/acton/compare/v0.7.0...v0.7.1
[0.7.2]: https://github.com/actonlang/acton/compare/v0.7.1...v0.7.2
[0.7.3]: https://github.com/actonlang/acton/compare/v0.7.2...v0.7.3
[0.7.4]: https://github.com/actonlang/acton/compare/v0.7.3...v0.7.4
[0.8.0]: https://github.com/actonlang/acton/compare/v0.7.4...v0.8.0
[0.9.0]: https://github.com/actonlang/acton/compare/v0.8.0...v0.9.0
[0.9.1]: https://github.com/actonlang/acton/compare/v0.9.0...v0.9.1
[0.10.0]: https://github.com/actonlang/acton/compare/v0.9.1...v0.10.0
[0.11.0]: https://github.com/actonlang/acton/compare/v0.10.0...v0.11.0
[0.11.1]: https://github.com/actonlang/acton/compare/v0.11.0...v0.11.1
[0.11.2]: https://github.com/actonlang/acton/compare/v0.11.1...v0.11.2
[0.11.3]: https://github.com/actonlang/acton/compare/v0.11.2...v0.11.3
[0.11.4]: https://github.com/actonlang/acton/compare/v0.11.3...v0.11.4
[0.11.5]: https://github.com/actonlang/acton/compare/v0.11.4...v0.11.5
[0.11.6]: https://github.com/actonlang/acton/compare/v0.11.5...v0.11.6
[0.11.7]: https://github.com/actonlang/acton/compare/v0.11.6...v0.11.7
[0.12.0]: https://github.com/actonlang/acton/compare/v0.11.7...v0.12.0
[0.13.0]: https://github.com/actonlang/acton/compare/v0.12.0...v0.13.0
[0.13.1]: https://github.com/actonlang/acton/compare/v0.13.0...v0.13.1
[0.14.0]: https://github.com/actonlang/acton/compare/v0.13.1...v0.14.0
[0.15.0]: https://github.com/actonlang/acton/compare/v0.14.0...v0.15.0
[0.16.0]: https://github.com/actonlang/acton/compare/v0.15.0...v0.16.0
[0.16.1]: https://github.com/actonlang/acton/compare/v0.16.0...v0.16.1
[0.16.2]: https://github.com/actonlang/acton/compare/v0.16.1...v0.16.2
[0.16.3]: https://github.com/actonlang/acton/compare/v0.16.2...v0.16.3
[0.16.4]: https://github.com/actonlang/acton/compare/v0.16.3...v0.16.4
[0.16.5]: https://github.com/actonlang/acton/compare/v0.16.4...v0.16.5
[0.16.6]: https://github.com/actonlang/acton/compare/v0.16.5...v0.16.6
[0.16.7]: https://github.com/actonlang/acton/compare/v0.16.6...v0.16.7
[0.16.8]: https://github.com/actonlang/acton/compare/v0.16.7...v0.16.8
[0.16.9]: https://github.com/actonlang/acton/compare/v0.16.8...v0.16.9
[0.16.10]: https://github.com/actonlang/acton/compare/v0.16.9...v0.16.10
[0.16.11]: https://github.com/actonlang/acton/compare/v0.16.10...v0.16.11
[0.16.12]: https://github.com/actonlang/acton/compare/v0.16.11...v0.16.12
[0.16.13]: https://github.com/actonlang/acton/compare/v0.16.12...v0.16.13
[0.17.0]: https://github.com/actonlang/acton/compare/v0.16.13...v0.17.0
[0.17.1]: https://github.com/actonlang/acton/compare/v0.17.0...v0.17.1
[0.17.2]: https://github.com/actonlang/acton/compare/v0.17.1...v0.17.2
[0.17.3]: https://github.com/actonlang/acton/compare/v0.17.2...v0.17.3
[0.17.4]: https://github.com/actonlang/acton/compare/v0.17.3...v0.17.4
[0.17.5]: https://github.com/actonlang/acton/compare/v0.17.4...v0.17.5
[0.17.6]: https://github.com/actonlang/acton/compare/v0.17.5...v0.17.6
[0.17.7]: https://github.com/actonlang/acton/compare/v0.17.6...v0.17.7
[0.17.8]: https://github.com/actonlang/acton/compare/v0.17.7...v0.17.8
[0.17.9]: https://github.com/actonlang/acton/compare/v0.17.8...v0.17.9
[0.17.10]: https://github.com/actonlang/acton/compare/v0.17.9...v0.17.10
[0.17.11]: https://github.com/actonlang/acton/compare/v0.17.10...v0.17.11
[0.17.12]: https://github.com/actonlang/acton/compare/v0.17.11...v0.17.12
[0.18.0]: https://github.com/actonlang/acton/compare/v0.17.12...v0.18.0
[0.18.1]: https://github.com/actonlang/acton/compare/v0.18.0...v0.18.1
[0.18.2]: https://github.com/actonlang/acton/compare/v0.18.1...v0.18.2
[0.19.0]: https://github.com/actonlang/acton/compare/v0.18.2...v0.19.0
[0.19.1]: https://github.com/actonlang/acton/compare/v0.19.0...v0.19.1
[0.19.2]: https://github.com/actonlang/acton/compare/v0.19.1...v0.19.2
[0.19.3]: https://github.com/actonlang/acton/compare/v0.19.2...v0.19.3
[0.19.4]: https://github.com/actonlang/acton/compare/v0.19.3...v0.19.4
[0.19.5]: https://github.com/actonlang/acton/compare/v0.19.4...v0.19.5
[0.20.0]: https://github.com/actonlang/acton/compare/v0.19.5...v0.20.0
[0.20.1]: https://github.com/actonlang/acton/compare/v0.20.0...v0.20.1
[0.20.2]: https://github.com/actonlang/acton/compare/v0.20.1...v0.20.2
[0.20.3]: https://github.com/actonlang/acton/compare/v0.20.2...v0.20.3
[0.20.4]: https://github.com/actonlang/acton/compare/v0.20.3...v0.20.4
[0.20.5]: https://github.com/actonlang/acton/compare/v0.20.4...v0.20.5
[0.20.6]: https://github.com/actonlang/acton/compare/v0.20.5...v0.20.6
[0.20.7]: https://github.com/actonlang/acton/compare/v0.20.6...v0.20.7
[0.20.8]: https://github.com/actonlang/acton/compare/v0.20.7...v0.20.8
[0.20.9]: https://github.com/actonlang/acton/compare/v0.20.8...v0.20.9
[0.20.10]: https://github.com/actonlang/acton/compare/v0.20.9...v0.20.10
[0.20.11]: https://github.com/actonlang/acton/compare/v0.20.10...v0.20.11
[0.20.12]: https://github.com/actonlang/acton/compare/v0.20.11...v0.20.12
[0.20.13]: https://github.com/actonlang/acton/compare/v0.20.12...v0.20.13
[0.20.14]: https://github.com/actonlang/acton/compare/v0.20.13...v0.20.14
[0.20.15]: https://github.com/actonlang/acton/compare/v0.20.14...v0.20.15
[0.20.16]: https://github.com/actonlang/acton/compare/v0.20.15...v0.20.16
[0.20.17]: https://github.com/actonlang/acton/compare/v0.20.16...v0.20.17
[0.20.18]: https://github.com/actonlang/acton/compare/v0.20.17...v0.20.18
[0.20.19]: https://github.com/actonlang/acton/compare/v0.20.18...v0.20.19
[0.20.20]: https://github.com/actonlang/acton/compare/v0.20.19...v0.20.20
[0.20.21]: https://github.com/actonlang/acton/compare/v0.20.20...v0.20.21
[0.20.22]: https://github.com/actonlang/acton/compare/v0.20.21...v0.20.22
[0.20.23]: https://github.com/actonlang/acton/compare/v0.20.22...v0.20.23
[0.20.24]: https://github.com/actonlang/acton/compare/v0.20.23...v0.20.24
[0.20.25]: https://github.com/actonlang/acton/compare/v0.20.24...v0.20.25
[0.20.26]: https://github.com/actonlang/acton/compare/v0.20.25...v0.20.26
[0.20.27]: https://github.com/actonlang/acton/compare/v0.20.26...v0.20.27
[0.20.28]: https://github.com/actonlang/acton/compare/v0.20.27...v0.20.28
[0.20.29]: https://github.com/actonlang/acton/compare/v0.20.28...v0.20.29
[0.20.30]: https://github.com/actonlang/acton/compare/v0.20.29...v0.20.30
[0.20.31]: https://github.com/actonlang/acton/compare/v0.20.30...v0.20.31
[0.20.32]: https://github.com/actonlang/acton/compare/v0.20.31...v0.20.32
[0.20.33]: https://github.com/actonlang/acton/compare/v0.20.32...v0.20.33
[0.20.34]: https://github.com/actonlang/acton/compare/v0.20.33...v0.20.34
[0.21.0]: https://github.com/actonlang/acton/compare/v0.20.34...v0.21.0
[0.21.1]: https://github.com/actonlang/acton/compare/v0.21.0...v0.21.1
[0.21.2]: https://github.com/actonlang/acton/compare/v0.21.1...v0.21.2
[0.21.3]: https://github.com/actonlang/acton/compare/v0.21.2...v0.21.3
[0.22.0]: https://github.com/actonlang/acton/compare/v0.21.3...v0.22.0
[0.23.0]: https://github.com/actonlang/acton/compare/v0.22.0...v0.23.0
[0.23.1]: https://github.com/actonlang/acton/compare/v0.23.0...v0.23.1
[0.23.2]: https://github.com/actonlang/acton/compare/v0.23.1...v0.23.2
[0.23.3]: https://github.com/actonlang/acton/compare/v0.23.2...v0.23.3
[0.23.4]: https://github.com/actonlang/acton/compare/v0.23.3...v0.23.4
[0.23.5]: https://github.com/actonlang/acton/compare/v0.23.4...v0.23.5
[0.23.6]: https://github.com/actonlang/acton/compare/v0.23.5...v0.23.6
[0.23.7]: https://github.com/actonlang/acton/compare/v0.23.6...v0.23.7
[0.23.8]: https://github.com/actonlang/acton/compare/v0.23.7...v0.23.8
[0.23.9]: https://github.com/actonlang/acton/compare/v0.23.8...v0.23.9
[0.23.10]: https://github.com/actonlang/acton/compare/v0.23.9...v0.23.10
[0.23.11]: https://github.com/actonlang/acton/compare/v0.23.10...v0.23.11
[0.23.12]: https://github.com/actonlang/acton/compare/v0.23.11...v0.23.12
[0.23.13]: https://github.com/actonlang/acton/compare/v0.23.12...v0.23.13
[0.23.14]: https://github.com/actonlang/acton/compare/v0.23.13...v0.23.14
[0.23.15]: https://github.com/actonlang/acton/compare/v0.23.14...v0.23.15
[0.23.16]: https://github.com/actonlang/acton/compare/v0.23.15...v0.23.16
[0.23.17]: https://github.com/actonlang/acton/compare/v0.23.16...v0.23.17
[0.23.18]: https://github.com/actonlang/acton/compare/v0.23.17...v0.23.18
[0.23.19]: https://github.com/actonlang/acton/compare/v0.23.18...v0.23.19
[0.23.20]: https://github.com/actonlang/acton/compare/v0.23.19...v0.23.20
[0.23.21]: https://github.com/actonlang/acton/compare/v0.23.20...v0.23.21
[0.24.0]: https://github.com/actonlang/acton/compare/v0.23.21...v0.24.0
[0.24.1]: https://github.com/actonlang/acton/compare/v0.24.0...v0.24.1
[0.25.0]: https://github.com/actonlang/acton/compare/v0.24.1...v0.25.0
[0.26.0]: https://github.com/actonlang/acton/compare/v0.25.0...v0.26.0
[0.27.0]: https://github.com/actonlang/acton/compare/v0.26.0...v0.27.0
[0.28.0]: https://github.com/actonlang/acton/compare/v0.27.0...v0.28.0
[0.28.1]: https://github.com/actonlang/acton/compare/v0.28.0...v0.28.1
[0.28.2]: https://github.com/actonlang/acton/compare/v0.28.1...v0.28.2
[0.28.3]: https://github.com/actonlang/acton/compare/v0.28.2...v0.28.3
[0.29.0]: https://github.com/actonlang/acton/compare/v0.28.3...v0.29.0
[0.29.1]: https://github.com/actonlang/acton/compare/v0.29.0...v0.29.1
[0.30.0]: https://github.com/actonlang/acton/compare/v0.29.1...v0.30.0
[0.31.0]: https://github.com/actonlang/acton/compare/v0.30.0...v0.31.0
[0.32.0]: https://github.com/actonlang/acton/compare/v0.31.0...v0.32.0
[0.33.0]: https://github.com/actonlang/acton/compare/v0.32.0...v0.33.0

[homebrew-acton#7]: https://github.com/actonlang/homebrew-acton/pull/7
[homebrew-acton#28]: https://github.com/actonlang/homebrew-acton/pull/28

[#3628]: https://github.com/actonlang/acton/pull/3628
[#3629]: https://github.com/actonlang/acton/pull/3629
[#3630]: https://github.com/actonlang/acton/pull/3630
[#3632]: https://github.com/actonlang/acton/pull/3632
[#3633]: https://github.com/actonlang/acton/pull/3633
[#3634]: https://github.com/actonlang/acton/pull/3634
[#3635]: https://github.com/actonlang/acton/pull/3635
[#3636]: https://github.com/actonlang/acton/pull/3636
[#3637]: https://github.com/actonlang/acton/pull/3637
[#3638]: https://github.com/actonlang/acton/pull/3638
[#3639]: https://github.com/actonlang/acton/pull/3639
[#3640]: https://github.com/actonlang/acton/pull/3640
[#3641]: https://github.com/actonlang/acton/pull/3641
[#3642]: https://github.com/actonlang/acton/pull/3642
[#3643]: https://github.com/actonlang/acton/pull/3643
[#3645]: https://github.com/actonlang/acton/pull/3645
[#3646]: https://github.com/actonlang/acton/pull/3646
[#3647]: https://github.com/actonlang/acton/pull/3647
[#3648]: https://github.com/actonlang/acton/pull/3648
[#3649]: https://github.com/actonlang/acton/pull/3649
[#3650]: https://github.com/actonlang/acton/pull/3650
[#3653]: https://github.com/actonlang/acton/pull/3653
[#3654]: https://github.com/actonlang/acton/pull/3654
[#3655]: https://github.com/actonlang/acton/pull/3655
[#3656]: https://github.com/actonlang/acton/pull/3656
[#3657]: https://github.com/actonlang/acton/pull/3657
[#3658]: https://github.com/actonlang/acton/pull/3658
[#3659]: https://github.com/actonlang/acton/pull/3659
[#3660]: https://github.com/actonlang/acton/pull/3660
[#3661]: https://github.com/actonlang/acton/pull/3661
[#3662]: https://github.com/actonlang/acton/pull/3662
[#3663]: https://github.com/actonlang/acton/pull/3663
[#3664]: https://github.com/actonlang/acton/pull/3664
[#3665]: https://github.com/actonlang/acton/pull/3665
[#3666]: https://github.com/actonlang/acton/pull/3666
[#3667]: https://github.com/actonlang/acton/pull/3667
[#3668]: https://github.com/actonlang/acton/pull/3668
[#3669]: https://github.com/actonlang/acton/pull/3669
[#3670]: https://github.com/actonlang/acton/pull/3670
[#3671]: https://github.com/actonlang/acton/pull/3671
[#3672]: https://github.com/actonlang/acton/pull/3672
[#3673]: https://github.com/actonlang/acton/pull/3673
[#3676]: https://github.com/actonlang/acton/pull/3676
[#3679]: https://github.com/actonlang/acton/pull/3679
