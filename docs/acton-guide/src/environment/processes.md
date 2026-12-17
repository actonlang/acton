# Child processes

Start other programs through `env.process`. There are two ways to do
it, depending on whether the program's output is needed as it arrives
or only once the program has finished.

`env.process.run` starts a program and calls `on_exit` once it has
finished, with everything it wrote to stdout and stderr. `on_error` is
called instead if the program cannot be started.

```python
actor main(env):
    def exited(p, exit_code, term_signal, stdout_buf, stderr_buf):
        print("Exit code:", exit_code)
        print("Output:", stdout_buf.decode())
        env.exit(0)

    def failed(p, error):
        print("Could not run the program:", error)
        env.exit(1)

    action def __startup__():
        env.process.run(["echo", "hello"], exited, failed)
```

`env.process.spawn` starts a program and calls `on_stdout` and
`on_stderr` with its output as it arrives. They get `None` when the
stream is closed. `spawn` returns the `Process`, which takes input with
`write` and `done_writing`.

```python
actor main(env):
    def stdout_received(p, data):
        if data is not None:
            print("Output:", data.decode())

    def stderr_received(p, data):
        if data is not None:
            print("Error output:", data.decode())

    def exited(p, exit_code, term_signal):
        print("Exit code:", exit_code)
        env.exit(0)

    def failed(p, error):
        print("Could not run the program:", error)
        env.exit(1)

    action def __startup__():
        p = env.process.spawn(["cat"], stdout_received, stderr_received, exited, failed)
        p.write(b"hello\n")
        p.done_writing()
```

Both take these optional arguments:

- `workdir`, the working directory of the program, by default the
  current one
- `env`, a `dict[str, str]` with the environment of the program, by
  default the current environment. When it has no `PATH`, the program
  gets the current `PATH`.
- `timeout`, the number of seconds after which the program is stopped
- `terminate_on_exit`, `True` to send SIGTERM to the program if it still
  runs when your Acton program exits. By default, it keeps running.
- `inherit_stdin`, `inherit_stdout` and `inherit_stderr`, `True` to give
  the program your program's own stream in place of a pipe, as described
  below

A running `Process` also has `pid()`, `signal(n)`, `terminate()`, which
sends SIGTERM, `kill()`, which sends SIGKILL, and `stop()`, which sends
SIGTERM and, one second later, SIGKILL.

On Unix, after Ctrl-C in a terminal, a program started with
`terminate_on_exit` gets SIGINT from the terminal and then SIGTERM when
your Acton program exits.

## Your program's stdin, stdout and stderr

A started program gets pipes for stdin, stdout and stderr, which your
Acton program writes and reads. `inherit_stdin=True`,
`inherit_stdout=True` and `inherit_stderr=True` give it your program's
own stream instead, which can be a terminal, a pipe or a file. A program
that checks for a terminal then finds one, so it prints in colour and
can ask questions.

```python
actor main(env):
    def exited(p, exit_code, term_signal, stdout_buf, stderr_buf):
        env.exit(exit_code)

    def failed(p, error):
        print("Could not run the program:", error)
        env.exit(1)

    action def __startup__():
        env.process.run(["npm", "init"], exited, failed,
                        inherit_stdin=True, inherit_stdout=True,
                        inherit_stderr=True)
```

Your program reads nothing from an inherited stream. `run` gives `b""`
for an inherited stdout or stderr, and the `on_stdout` or `on_stderr`
callback of `spawn` gets `None` right after the start. With an inherited
stdin, `write` and `done_writing` do nothing. Each stream is chosen on
its own: with only stdin and stderr inherited, a program can ask its
questions on the terminal while your program reads its answer from
stdout.

What your program printed before the start comes out before what the
started program writes. While it runs, both write to the same place, so
their output can mix.

Do not read stdin with `env.stdio.stdin_install` while a started program
inherits it, since the two would split the input between them. Terminal
settings made with `env.stdio.set_stdin`, such as raw mode, apply to the
started program as well, because it uses the same terminal.

## Common patterns

Use `run` when the program's output is only needed once it has
finished, as for most commands. Use `spawn` when the program runs for a
long time, reads input, or produces output that should be handled as it
arrives. When the output is for the person at the terminal and not for
your program, inherit stdout and stderr.

`run` and `spawn` are actor calls, so a call whose result is not used
returns before the program has started. Use the result, as in
`p = env.process.spawn(...)`, when the code that follows needs the
program to be running.

<div class="advanced-content">
<p>Starting processes is authority over the outside world, and it comes
from <code>env.process</code>, an <code>EnvProcess</code>. A helper that
starts programs can take <code>env.process</code> instead of the whole
<code>env</code>, but that limits it less than it seems. The programs it
starts can do anything that the user who runs your program can do. They
get your program's environment variables, unless <code>env</code>
replaces them, and its stdin with <code>inherit_stdin</code>.</p>
</div>
