# Compilation

Acton is a compiled language and as such, outputs binary executables.

While compiled languages are often associated with long compilation times that slow down development, Acton goes to great lengths to offer a great developer experience. Content hashing is used extensively to carefully invalidate and recompile only necessary parts, see [incremental compilation](compilation/incremental.md) for more details.

It is possible to influence the compilation process and the output in various ways.
For application settings in `Build.act`, including garbage collector tuning,
see [Application build options](compilation/build_options.md).

## Optimization modes

Use these flags to select an optimization mode:

- `--debug` compiles quickly and includes debug symbols. The program, its dependencies and the standard library are not optimized. The Acton base library, which holds the run time system, and the C libraries that come with Acton, such as the garbage collector, are optimized with their safety checks kept, as in a `--safe` build.
- `--debug-all` is `--debug` with base and those C libraries unoptimized too, for stepping through them in a debugger. Programs run slower.
- `--safe` selects an optimized build with backend safety checks enabled.
- `--fast` optimizes for execution speed.
- `--small` optimizes for a smaller binary size.

Ordinary builds and tests, including stress tests, default to `--debug`.
Performance and scaling tests (`acton test perf` and `acton test scale`)
default to `--fast`.

For an optimized project build, use `acton build --fast`. For standalone
files, use `acton --fast foo.act`.

The compatibility aliases `--release` and `--release=fast` select `--fast`.
`--release=safe` selects `--safe`, and `--release=small` selects `--small`.

The mode flags are mutually exclusive. `--optimize MODE` accepts the same
mode names and takes precedence over a mode flag or compatibility alias.

## Shared library in debug builds

In a `--debug` or `--debug-all` build, base and the C libraries that come with it are in one shared library, `libActon.dylib` on macOS and `libActon.so` on Linux. All programs load the same library from Acton's cache, `~/.cache/acton`, so they are smaller and quicker to build. If you clear the cache, build the programs again.

For a debug program that you can copy on its own, for example into a container, use `--static`, which puts base in the program:

```sh
acton build --static
```

A `--static` program still loads the C library of the system. For a program without any run time dependencies, see [musl](#statically-linked-executables-using-musl-for-portability).

The `--safe`, `--fast` and `--small` modes always put base in the program, and so do debug builds for musl, for Windows and for another kind of machine than your own.

## Zig code generation

The compiler generates C, which Zig's C compiler compiles. With
`--zig-codegen` it generates Zig instead, for the modules of the project, of
its dependencies, of base and of std:

```sh
acton build --zig-codegen
```

This is experimental and will replace the C. Programs behave the same, with
these differences for now:

- Numerical loops over `array[float]` and `matrix[float]` are much slower. The
  compiler has fast versions of such loops, which only generated C uses.
- Debuggers and backtraces show the file and line of the generated Zig. In C
  the `#line` directive names the line of the Acton source that the code comes
  from, and Zig has no such directive.
- A class whose memory layout an extension defines must have it in Zig, in an
  `.ext.zig` file. Functions and methods in `.ext.c` files work as before.

## Optimized for native CPU features

The default target is somewhat conservative to ensure a reasonable amount of compatibility. On Linux, the default target is GNU Libc version 2.27 which makes it possible to run Acton programs on Ubuntu 18.04 and similar old operating systems. Similarly, a generic x86_64 CPU is assumed which means that newer extra CPU instruction sets are not used.

To compile an executable optimized for the local computer, use `--target native`. In many cases it can lead to a significant faster program, often running 30% to 100% faster.

## Statically linked executables using musl for portability

On Linux, executable programs can be statically linked using the Musl C library, which maximizes portability as there are no runtime dependencies at all.

To compile an executable optimized for portability using musl on x86_64, use `--target x86_64-linux-musl`.

A default compiled program is dynamically linked with GNU libc & friends
```
$ acton helloworld.act
Building file helloworld.act
  Compiling helloworld.act for release
   Finished compilation in   0.013 s
  Final compilation step
   Finished final compilation step in   0.224 s
$ ldd helloworld
        linux-vdso.so.1 (0x00007fff2975b000)
        libm.so.6 => /lib/x86_64-linux-gnu/libm.so.6 (0x00007f11f472a000)
        libpthread.so.0 => /lib/x86_64-linux-gnu/libpthread.so.0 (0x00007f11f4725000)
        libc.so.6 => /lib/x86_64-linux-gnu/libc.so.6 (0x00007f11f4544000)
        libdl.so.2 => /lib/x86_64-linux-gnu/libdl.so.2 (0x00007f11f453f000)
        /lib64/ld-linux-x86-64.so.2 (0x00007f11f4827000)
$
```

A program linked statically towards Musl has no run time dependencies:

```
$ acton helloworld.act --target x86_64-linux-musl
Building file helloworld.act
  Compiling helloworld.act for release
   Finished compilation in   0.013 s
  Final compilation step
   Finished final compilation step in   0.224 s
$ ldd helloworld
        not a dynamic executable
$
```

Although untested, static linking with musl should work on other CPU architectures.

MacOS does not support static compilation.

## Cross-compilation

Acton supports cross-compilation, which means that it is possible to run develop on one computer, say a Linux computer with an x86-64 CPU but build an executable binary that can run on a MacOS computer.

Here's such an example. We can see how per default, the output is an ELF binary for x86-64. By setting the `--target` argument, `acton` will instead produce an executable for a Mac.
```
$ acton --quiet helloworld.act
$ file helloworld
helloworld: ELF 64-bit LSB executable, x86-64, version 1 (SYSV), dynamically linked, interpreter /lib64/ld-linux-x86-64.so.2, for GNU/Linux 2.0.0, with debug_info, not stripped
$ acton --quiet helloworld.act --target x86_64-macos-none
$ file helloworld
helloworld: Mach-O 64-bit x86_64 executable, flags:<NOUNDEFS|DYLDLINK|TWOLEVEL|PIE>
```

It is not only possible to compile for other operating systems, but also for other CPU architectures. For example, use `--target aarch64-macos-any` to produce a binary executable for an Apple M1/M2 CPU.

## Prebuilt libraries

Acton ships with prebuilt libraries for the local platforms default target, i.e. if you install Acton on a x86-64 Linux machine, it will have libraries prebuilt for x86_64-linux-gnu.2.27. The default target uses these prebuilt libraries which results in a fast build:
```
$ acton helloworld.act
Building file helloworld.act
  Compiling helloworld.act for release
   Finished compilation in   0.013 s
  Final compilation step
   Finished final compilation step in   0.224 s
$
```

When targeting something that is not the default target, the entire Acton system, including builtins, the run time system, the standard library and external library dependencies is built from source and can take a significant amount of time. The build process is highly parallelized and cached. For example, on an AMD 5950X with 16 cores / 32 threads, it takes around 7 seconds to do a complete rebuild for a small Acton program as can be seen here:
```
$ acton helloworld.act --target aarch64-macos-none
Building file helloworld.act
  Compiling helloworld.act for release
   Finished compilation in   0.012 s
  Final compilation step
   Finished final compilation step in   6.847 s
$
```

## Build cache

In an Acton project, there is a build cache, is is stored in a directory called `build-cache` in the project directory. The cache is always used for the project local files. If a non-default `--target` is being used, the built output of the Acton system is also stored in the cache, which means that it is only the first time around that it is slow. Any subsequent build is going to use the cache and run very fast. Like in this example, where the first invocation takes 6.120 seconds and the second one runs in 0.068 seconds.

```
$ acton new hello
Created project hello
Enter your new project directory with:
  cd hello
Compile:
  acton build
Run:
  ./out/bin/hello

Initialized empty Git repository in /home/kll/hello/.git/
$ cd hello/
$ acton build --target native
Building project in /home/kll/hello
  Compiling hello.act for release
   Finished compilation in   0.012 s
  Final compilation step
   Finished final compilation step in   6.120 s
$ acton build --target native
Building project in /home/kll/hello
  Compiling hello.act for release
   Already up to date, in    0.000 s
  Final compilation step
   Finished final compilation step in   0.068 s
$
```

When compiling standalone .act files, there is no project and thus no persistent cache, so using a custom `--target` will always incur a penalty.
