# Debugging

## Debugging an Acton program

Run `make acton-lldb` at the repository root. Start the debugger with
`.build/acton-lldb/bin/acton-lldb path/to/program` on a debug build of
your program. For an editor, use `.build/acton-lldb/bin/lldb-dap`.
Both tools load the Acton plugin automatically.

To keep using a host LLDB with Python support, run `make lldb-plugin`
and load the plugin with `plugin load /path/to/acton/dist/lldb/acton.dylib`
on macOS or `plugin load /path/to/acton/dist/lldb/acton.so` on Linux.

Use `b file.act:42` for a source breakpoint when the binary has Acton
line information. Use `acton break module.Actor.method` to stop inside the
actor handling a message or `acton break --raise` to stop before the RTS
unwinds an exception. After `run`, inspect the stack with `bt` and move
between Acton frames with `up` and `down`. Both `frame variable` and `p`
show Acton values. Use `thread backtrace` and `frame select N` to inspect
the underlying native frames.

If a caller has suspended at an `await`, its native call has already
returned. Use `acton actor` to see the running actor, its mailbox and the
actors waiting for its messages. Use `acton actor --root` to follow the
root actor's waits. See `utils/lldb/README.md` for the build options, an
example session and the collector commands.

## Stepping through the runtime

A Debug build, the default for `acton build` and `acton test`, compiles the
program, its Acton and Zig dependencies, std's modules and the DB client of
`--db` programs without optimization. base, which holds the RTS and the
builtins, and the third-party C libraries of base, backend and std, such as
the garbage collector, libuv, mbedtls and pcre2, are compiled with
ReleaseSafe: optimized, with Zig's safety checks kept. In C code these are
UBSan's checks, but bsdnt and protobuf-c are built without UBSan in every
mode. In ReleaseSafe a failed check stops the program with a trap instruction
and does not name the check. On x86-64 Linux and macOS the RTS then prints
`ERROR: illegal instruction` and a backtrace, on arm64 it prints nothing.
Optimized code is also hard to step through in a debugger. Build with
`--debug-all` for both: it compiles base and these libraries in Debug mode
too, where UBSan prints the check that failed and its source line.

mimalloc, which a program uses with the `malloc` build option, defines
`NDEBUG` and `MI_DEBUG=0` in every mode but Debug, so its debug checks, such
as those for a double free or a corrupted free list, run only in a
`--debug-all` build. The garbage collector's build defines `NDEBUG` in every
mode but Debug too, but the collector checks its assertions (`GC_ASSERT`)
only with its `enable_gc_assertions` option, which base does not set, and
it has no plain `assert()` calls.

The mode is chosen in `base/build.zig` as `base_optimize`, and
`backend/build.zig`, `std/build.zig` and `builder/build.zig` compute it the
same way from the `debug_all` option. They must agree: Zig builds a
dependency once for each set of options and mode that packages request it
with, so a mismatch gives a `--db` program two builds of the collector.

The same files turn LTO off for the C libraries in a Debug build. The
`build.zig` of every library but the collector turns on ThinLTO when the
library is not built in Debug mode, except for macOS. In a Debug build, every
link of a program would then compile the libraries' code again.
