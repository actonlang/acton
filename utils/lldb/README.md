# Debugging Acton programs with LLDB

The native plugin makes `bt`, `up` and `down` follow Acton frames and adds
value summaries to `frame variable` and `p`. The `acton` commands provide
actor inspection, exception breakpoints and more detailed views.
It uses the public C++ SB API. It runs in the debugger and reads memory and
debug information without executing code in the stopped program.

## Build acton-lldb

From the Acton repository root, run

```sh
make acton-lldb
.build/acton-lldb/bin/acton-lldb path/to/program
```

The debugger and the adjacent `lldb-dap` adapter have the native plugin
built in. Both recognize `.act` files and the Acton DWARF language code
(`0xac70`). LLDB uses its Clang type reader for the generated types.
The debugger has no Acton expression evaluator or Python interpreter.
Use a host LLDB with Python support for the collector commands below.

`make test-acton-lldb` tests the unpacked debugger. It compiles a small
Zig function with an Acton line map, sets a breakpoint in `probe.act` and
checks the language, argument and local variable. This needs permission
to launch a process under the debugger.

### Build inputs and cache

The build supports arm64 and x86-64 on macOS 15+ and Ubuntu 24.04.
Use Xcode or the Command Line Tools on macOS, with CMake, Ninja, zstd and
xz. On Ubuntu, install the packages listed in
[the workflow](../../.github/workflows/acton-lldb.yml). Both hosts need
Git, curl and `shasum`. Set `JOBS` to change the default of four build jobs.

Acton builds LLDB from a pinned LLVM checkout with `llvm.patch` and the
sources in this directory. The macOS builds reuse the LLVM and Clang
archives from the existing `actonlang/zig` bootstrap cache. Zig's Linux
archives target musl, so Ubuntu uses the matching prebuilt LLVM and Clang
SDK for glibc. A pinned Acton Zig provides libc++ on macOS and generates
the test fixture on all hosts. Building the debugger needs neither a
local Acton compiler nor a new Zig release.

The build stores packages, downloads and incremental builds under
`.build/acton-lldb`. Set `ACTON_LLDB_DIR` to use another directory.
`bash utils/lldb/build.sh --key` prints the host package key. A cached
archive skips compilation. A plugin edit reuses the local LLDB build tree.

The **Build acton-lldb** workflow runs on debugger changes or manual
dispatch. It caches the tested archive and checksum per runner and build
key, and uploads them as an artifact for each host. To use one, unpack
the artifact and run `shasum -a 256 -c SHA256SUMS` before extracting the
tarball. Keep `bin` and `lib` together. These builds are independent of
the normal Acton and Zig releases.

## Load the plugin in a host LLDB

Run `make lldb-plugin` at the repository root. This is an optional host
build. The ordinary Acton build still ships the [Python helper](#python-helper).

- On macOS, the target fetches the public LLDB headers from the Swift 6.0.3
  release into `deps-download`. These match Apple LLDB 1600 with Swift 6.0.3.
  Use `LLDB_SWIFT_TAG` to select another Swift release.
- On Linux, install the development headers for your LLDB and set
  `LLVM_CONFIG` if you use a versioned `llvm-config`. Load `acton.so` in
  place of `acton.dylib` in the examples below.
- On either platform, set `LLDB_INCLUDE=/path/to/lldb/include` to use your
  own headers. The directory must contain `lldb/API`. Use headers matching
  the debugger that will load the plugin. `HOST_CXX` selects the host C++17
  compiler.

Start LLDB on a debug build of an Acton program. For a permanent setup, put
the first command with an absolute path in `~/.lldbinit`. If you already
import the Python helper there, put that import **after** the native plugin.
Use `lldb -x` to try this in a fresh session without your startup file.

```text
(lldb) plugin load /path/to/acton/dist/lldb/acton.dylib
(lldb) help acton
(lldb) acton break mymodule.MyActor.run
(lldb) run
(lldb) bt
(lldb) acton locals
(lldb) acton actor
```

With `lldb-dap`, put the same `plugin load` command in the launch
configuration's `initCommands`. The Variables pane and LLDB's `frame variable`
use the native summaries. The editor asks LLDB for frames directly, so
the Call Stack pane still includes the native frames.

## Breakpoints and frames

Use `bt` to see the Acton stack and `up` or `down` to move through it. The
plugin keeps the stop site and any explicitly selected frame visible. For
example, when stopped at `$RAISE`, `up` skips the inlined Zig runtime helper
and lands in the Acton function that raised the exception. `down` returns to
the throw site. LLDB displays the source for the selected frame.

The plugin installs these commands only over LLDB's default aliases and
delegates to LLDB on threads without Acton frames. Custom aliases are left
alone. Use `type category disable ActonNative` to switch back to native stack
navigation and values. Use `type category enable ActonNative` to restore both.

| Command | Effect |
| --- | --- |
| `bt [count]` | Show visible frames and argument values with the selected frame marked by `*`. |
| `up [count]`, `down [count]` | Move to an older or younger visible frame. |
| `thread backtrace`, `bt all` | Show the native stack of the selected thread or all threads. |
| `frame select N`, `frame select -r 1` | Go to an absolute frame number or move by one native frame. |
| `b file.act:42` | Set a source breakpoint using the binary's line table. |
| `acton break module.function` | Stop in a function, even without Acton source lines. |
| `acton break module.Actor.method` | Stop in the actor executing the method. To stop in the sender, use LLDB's `breakpoint set -n moduleQ_ActorD_method`. |
| `acton break file.act:42` | Use LLDB's source breakpoint resolver. `acton bp` is a synonym. |
| `acton break --raise` | Stop at the RTS `$RAISE` entry before the native stack unwinds. This includes caught exceptions. |
| `acton bt` | Show Acton frames and arguments. Add `-f` for all threads, `-a` for native frames, `--show-original` for generated names or `--no-arg-values` for just argument names. |
| `acton demangle [NAME]` | Decode a symbol or the selected function. |

The plugin uses the locations in the binary. When the line table points at
generated Zig, `bt` shows those locations. With Acton line information,
ordinary LLDB stepping, source breakpoints and source maps work on `.act`
files. If sources moved, use `settings set target.source-map /old/root /new/root`.
Optimizations and stops before a variable is initialized can leave values
unavailable or stale. Use `--debug-all` when debugging the RTS itself.

## Values and actors

`acton locals` hides compiler temporaries and shows Acton types and values.
Use `--args-only`, `--no-hide-meta`, `--no-demangle` or `--all` (include
statics and out-of-scope variables). `acton print` accepts a variable, field
path or integer list/tuple index, including negative indices. It also shows
the fields of a user object. These paths do not call methods or evaluate
arbitrary Acton expressions.

The plugin recognizes boxed and unboxed numbers, bigints, strings, bytes,
bytearrays, lists, tuples, dictionaries and sets. It uses dynamic method
tables for boxed elements, including those held as `value`. A preview shows
up to 12 items per collection, three levels deep. Inspections are bounded
even on corrupt or cyclic data. A raw address can mean that the necessary
symbols or type information are missing. When the debug info exposes only a
packed presence word for optional scalar fields, the object view shows the
mask and raw payloads. A zero payload alone cannot distinguish zero from
`None`.

`acton workers` lists the running actor of each worker. `acton actor` follows
the selected worker even in a helper function without `self`. It shows the
actor's class, signed runtime ID, address, fields, mailbox and outgoing
messages. `acton actor self`, `acton actor --root` and `acton actor 0x…`
inspect a particular actor. Match the message address in a mailbox with the
one a caller is waiting for. The plugin follows current waits and flags
cycles. It cannot recover calls that returned before an `await`.

## Try the test program

Run `make test-lldb` for a host LLDB session with each code generator. Set
`LLDB` to choose another LLDB executable. The integration test also loads
the Python collector tools and needs permission to launch child processes
under a debugger.

To step through the same program by hand after building Acton and the plugin,
run the following from the repository root.

```sh
tmp=$(mktemp -d)
cp utils/lldb/debugger.act "$tmp/"
dist/bin/acton "$tmp/debugger.act" --tempdir "$tmp/build"
lldb -x -o 'plugin load dist/lldb/acton.dylib' "$tmp/debugger"
```

At the breakpoint, the root actor is waiting for the worker. The worker
has sent itself a message which will be delivered after its continuation.

```text
(lldb) acton break debugger.observe
(lldb) run
(lldb) frame variable nums
(lldb) acton print pair[1]
pair[1] = "ok"
(lldb) acton actor
(lldb) acton actor --root
(lldb) up
(lldb) acton print self.items[0]
self.items[0] = 1
(lldb) acton break --raise
(lldb) continue
(lldb) bt
```

## Python helper

Load `command script import /path/to/acton/dist/lldb/acton.py` after the
native plugin to add `acton refs`, `acton jump0` and `acton outgoing`.
The GC commands can call collector functions in the stopped process.
Importing the script on its own still provides the original Python
commands and formatters described below.

Commands
- `acton bt` — Filtered backtrace with Acton demangling and argument values
  - Flags:
    - `-a, --all` include hidden frames (RTS, system)
    - `-f, --full` include all threads
    - `--no-demangle` turn off demangling
    - `--show-original` show original symbol next to demangled
    - `--hide-regex REGEX` add extra hide regex (repeatable)
    - `--clear-hides` clear previously added hide regexes
    - `--color/--no-color` toggle ANSI colors for file:line
    - `--no-arg-values` do not print argument values in bt
- `acton locals` — In‑scope args/locals with demangled names and value summaries
  - Flags:
    - `--no-demangle`
    - `--all` include statics, out‑of‑scope and artificial
    - `--args-only` only show function arguments
    - `--no-hide-meta` include meta/runtime variables (by default hides `$`/`__` vars, method tables, `$class`, and `C_cont`)
- `acton demangle [name]` — Demangle a single name; if omitted, uses the selected frame function
- `acton break <file.act>:<line>` — Set a breakpoint by Acton source location. Alias: `acton-bp`
- `acton refs [-s|--summary] [-d|--depth N] ADDRESS...` — What keeps GC objects alive (see below)
- `acton jump0` — The GC objects that each worker's `jump0` exception frame points to
- `acton outgoing ACTOR...` — The mailbox head and the `$outgoing` messages of actors

Aliases
- Hyphenated: `acton-bt`, `acton-locals`, `acton-demangle`, `acton-refs`, `acton-jump0`, `acton-outgoing`
- Dotted (if your LLDB accepts it): `acton.bt`, `acton.locals`, `acton.demangle`

Loading
1) One‑off inside LLDB:
   - `(lldb) command script import /absolute/path/to/acton/utils/lldb/acton.py`
   - Reload after edits with `-r`:
     - `(lldb) command script import -r /absolute/path/to/acton/utils/lldb/acton.py`
2) Auto‑load on startup (`~/.lldbinit`):
   - `command script import /absolute/path/to/acton/utils/lldb/acton.py`

Source breakpoints (Acton file:line)
- Requires debug info that references `.act` files (build with `acton --debug`).
- Examples:
  - `(lldb) breakpoint set -f stackdemo.act -l 7`
  - `(lldb) acton break stackdemo.act:7`
- If no locations resolve, the helper prints source‑map hints based on compile units. You can map build paths to your checkout:
  - `(lldb) settings set target.source-map /old/build/root /Users/me/src/acton`

What keeps a GC object alive
- `acton refs`, `acton jump0` and `acton outgoing` read a stopped program, at a breakpoint or attached with `lldb -p PID`. They take struct layouts from the debug info of the RTS and the collector. To find addresses, print the objects: an actor prints as `<$Actor -1089 keepaliveQ_Leaf at 0x107b03e20>`.
- `acton refs ADDRESS...` searches what the collector scans for pointers (its heap, its static roots, each thread's stack from the stack pointer up, and the registers) for words that point into the GC object at ADDRESS. Then it does the same for each marked GC object among them, until each branch ends at a root. ADDRESS is a number or an expression, such as `self`.
  - Each `<-` line is something that points into the object above it: a GC object (its start and the offset of the pointer in it, the symbol that its first word points to, which is the class of an Acton object, its size, mark bit and kind), a static root, a stack frame (with the local variable that holds the pointer), or a register.
  - The mark bits are those of the last collection. The walk does not go past unmarked objects, which were garbage then, nor past pointer-free objects, whose words the collector does not scan. In an object of the class kind, such as a message, the collector scans only the words that the descriptor of its class names, and in an object of count kind 4 + p, the kind of an object allocated by its field list, or by its struct in Zig code, whose pointers are exactly words 1 to p, such as a bigint or an iset, only words 1 to p, which the bitmap descriptor of the kind names: a word that the descriptor does not name is shown as not scanned, and the walk does not go on from it. Uncollectable objects are roots. Run a collection right before you stop the program, for example with `env.rts.gc()`.
  - `-s/--summary` prints one line per root instead of the tree, with the number of words in the root that lead to ADDRESS and the objects in between, for example `42x ?(272) <- stack of thread #11 (Worker 1), uv__io_poll`. `-d/--depth N` limits the walk to N objects (default 10).
  - Example: a `Leaf` actor with `__cleanup__` that a `Holder` actor keeps in a list:
    ```
    (lldb) acton refs 0x107b03e20
    searched 10 MiB of heap, 2 MiB of static roots, and the stacks (3 MiB) and registers of 24 threads
    0x107b03e20: keepaliveQ_LeafG_methods, 112 bytes, marked
      <- 0x107b07100+0: ?, 32 bytes, marked
        <- 0x107b07fc0+8: B_listG_methods, 32 bytes, marked
          <- 0x107b03f70+96: keepaliveQ_HolderG_methods, 112 bytes, marked
            <- 0x107a3fd80+104: keepaliveQ_mainG_methods, 128 bytes, marked
              <- static keepalive`root_actor+0
              <- 0x107a5ff20+16: B_MsgG_methods, 80 bytes, unmarked, class kind
    ```
- `acton jump0` prints, for every worker, `jump_top` and each word of the `jump0` exception frame in its `WorkerCtx` that points into a GC object. The first continuation in each call of `wt_work_cb()` pushes `jump0` with a setjmp, which saves the worker's registers in it, and the collector scans them until `clear_before_poll()` drops the frame before the worker polls. Example, in a `--fast` build stopped in a continuation on worker 3:
  ```
  (lldb) acton jump0
  worker 0: jump_top NULL, 0 of 26 words of jump0 are not 0
  worker 3: jump_top jump0, 12 of 26 words of jump0 are not 0
      buf: 0x104528000, ?
      buf+32: 0x10457ffa0, keepaliveQ_L_6procG_methods
  ```
- `acton outgoing ACTOR...` prints the head of each actor's mailbox and the messages in its `$outgoing` list, newest first, with the recipient of each. A continuation's messages wait there until the worker delivers them after the continuation. Example, at a breakpoint after `Sender.go` sent two messages:
  ```
  (lldb) acton outgoing self
  0x10524fe90 keepaliveQ_SenderG_methods: mailbox 0x105287f70, $outgoing 0x105287ed0
      message 0x105287ed0 to 0x10524ff00 keepaliveQ_LeafG_methods
      message 0x105287f20 to 0x10524ff00 keepaliveQ_LeafG_methods
  ```

Demangling and name rewrites
- Heuristics to improve readability:
  - `Q_` → `.` (module separators)
  - `D___` → `.` and `D_` → `.` (method separators)
  - `G_` → `.` (generic/section)
  - `$` → `.` (C identifiers like `to$int` → `to.int`)
  - Drop `B_` prefix for builtins (e.g. `B_str` → `str`)
  - Drop `U_` prefix for unboxed C locals and trim leading numeric index: `U_5v3` → `v3`
  - Strip trailing `.local` synthesized from `G_local`

Value summaries / pretty printing
- Backtrace arguments and locals:
  - Boxed values are stringified via `B_value.__str__` and printed. This covers objects/actors/classes (e.g. `<stackdemo.main object at 0x…>`), builtin numbers, etc.
  - Strings (`B_str`) are read directly and printed quoted (UTF‑8, with escaping).
  - Unboxed C types (e.g. `uint64_t`, `int64_t`) use LLDB’s native formatting.
  - The CPS continuation arg `C_cont` is hidden by default in `acton locals` and excluded from bt arg lists.
  - If stringification fails, we fall back to numeric conversions for simple builtins, then raw pointer.

Colors
- By default, `acton bt` prints file:line with colors (file in cyan, line in yellow). Use `--no-color` or set `ACTON_LLDB_NO_COLOR=1` to disable.

Environment overrides
- `ACTON_LLDB_HIDE_REGEX` — comma‑separated regexes to hide symbol names
- `ACTON_LLDB_NO_DEMANGLE` — disable demangling
- `ACTON_LLDB_SHOW_ORIGINAL` — print original symbol next to demangled
- `ACTON_LLDB_NO_COLOR` / `ACTON_LLDB_COLOR` — control colors
- `ACTON_LLDB_NO_ARG_VALUES` — disable argument value printing in bt

Batch usage examples
- Quick one‑liner:
  - `lldb examples/stackdemo -o 'command script import utils/lldb/acton.py' -o 'b stackdemo.act:7' -o 'run' -o 'acton locals' -o 'acton bt' --batch`
- With module‑wide breakpoints:
  - `lldb -o 'command script import utils/lldb/acton.py' -o 'br s -r "stackdemoQ_.*"' -o run -- examples/stackdemo`

Troubleshooting
- Ensure your binary has debug info pointing at `.act` files (compile with `acton --debug`).
- If bt/locals do not show Acton files, check source‑map settings.
- If value printing is slow or too verbose in bt, pass `--no-arg-values`.
