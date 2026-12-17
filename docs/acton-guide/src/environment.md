# Environment

The environment is your program's practical link to the outside world.
Most programs meet it first as the `env` argument passed to the root
actor.

The root actor receives the builtin environment actor `Env` as its
`env` parameter. `Env` is the runtime-provided handle for outside-world
access.

```python
actor main(env):
    action def __startup__():
        print("args:", env.argv)
        env.exit(0)
```

<div class="beginner-content">
<p>You can think of <code>env</code> as the handle your program receives
for talking to the world around it. It is passed into <code>main</code>;
it is not a hidden global that every function can reach automatically.
If a helper only needs one small piece of that power, pass the smaller
piece instead of the whole environment.</p>
</div>

`Env` provides, among other things:

- `env.argv` for command-line arguments
- `env.cap` for the root `WorldCap` capability
- `env.vars` for environment variables
- `env.stdio` for stdin, stdout, stderr and terminal settings
- `env.process` for starting child processes
- `env.random` for secure random numbers
- `env.exit(n)` to terminate the program

- [Environment variables](environment/variables.md)
- [Reading stdin input](environment/stdin.md)
- [Interactive stdin input](environment/interactive_stdin.md)
- [Child processes](environment/processes.md)
- [Random numbers](environment/random.md)

`env.vars`, `env.stdio` and `env.process` are actors. A call to one of
them works like any other actor call: a call whose result is not used
does not wait for the actor to run it, and the calls that one actor
makes to the same service run in the order they were made. See
[Async method calls](actors/async_method_call.md).

`env.stdio.out(s)` and `env.stdio.err(s)` write the `str` `s` to stdout
and stderr. `env.stdio.outb(b)` and `env.stdio.errb(b)` write the
`bytes` `b` unchanged, so binary data and output that is not valid UTF-8
reach stdout and stderr as they are. To be sure the output is written
before the program exits, wait for the call, as in
`await async env.stdio.out(s)`, before `env.exit(n)`.

Use a plain `env.exit(n)` to request shutdown with status `n`. Like other
actor calls used as statements, it is asynchronous: code after it can run
before shutdown starts. Put success work in an `else` branch after an error
exit, or return from a helper after requesting exit.

Exit does not wait for other actors to finish their work. Await the output,
cleanup or other operation that must finish before requesting exit; awaiting
`env.exit(n)` itself does not provide that ordering.

`env.random` is a class, so its methods run directly in the calling
actor. See [Random numbers](environment/random.md).

Use `env` when code needs process arguments, environment variables,
standard input, terminal configuration, child processes or random
numbers. Pass it only to the code that actually needs that access. When
a helper needs only one of the services, pass it that service, such as
`env.vars`, instead of the whole `env`.

<div class="advanced-content">
<p><code>env</code> is best understood as a bundle of process-level
capabilities, not as one ordinary argument. It carries authority over
things such as arguments, environment variables, standard input,
terminal configuration and child processes. If that whole bundle gets
threaded through many layers, those layers quietly become coupled to
process concerns even when they only need one small part of it.</p>

<p>In larger programs, treat the root actor as the place where broad
authority is received, then pass inward only the narrower capability or
value a helper actually needs. That keeps APIs honest about what they
depend on, makes tests easier to fake, and prevents a small utility
from accidentally gaining much wider access to the outside world than
its job requires.</p>
</div>
