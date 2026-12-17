# Standalone programs

Use `acton run` to compile and immediately run a standalone Acton program:

```console
acton run hello.act
acton run hello.act Johan
```

The source can have a `.act` extension or no extension. Compiler options go before the source file name; everything after it is passed to the program, including arguments beginning with `-`:

```console
acton run --fast hello.act --help
```

The executable and scratch build files go in a new private directory under the system temporary directory (`TMPDIR` when set). The directory is accessible only to your user and is removed after the program exits or compilation fails. No executable is left beside the source. To keep an executable, compile with `acton hello.act` and run `./hello` instead.

Programs run from your current working directory and can import `.act` modules beside the source. `acton run` ignores a surrounding project's `Build.act`. Program output and exit status pass through to the caller. [Program arguments](args.md) are available through `env.argv`; `env.argv[0]` is the temporary executable's path.

## Shebang

On Unix systems, add `#!/usr/bin/env runacton` as the first line to run a source file directly. `runacton` uses `acton run`, with the same temporary build behavior.

Source:
```python
#!/usr/bin/env runacton

actor main(env):
    action def __startup__():
        print("Hello World!")
        env.exit(0)
```

Ensure `acton` and `runacton` are on your `PATH`, set the executable bit, and run the file:
```console
chmod a+x hello.act
./hello.act
```

Output:
```console
Hello World!
```

An extensionless source file works the same way:

```console
mv hello.act hello
chmod a+x hello
./hello
```

Pass arguments after the file name, for example `./hello Johan`.

