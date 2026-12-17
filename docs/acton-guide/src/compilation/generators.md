# Generators

A generator produces files that a project commits, using tools that an
ordinary build cannot rely on: a program such as `npm` or `protoc-c`, or
the network. You run a generator by name with `acton build NAME`. A plain
`acton build` never runs one, so anyone who clones the project can build it
without those tools.

The build output of a web UI is a typical case. A generator runs `npm` and
writes the files, you commit them, and a
[derived module](derived_modules.md) embeds them in the program.

If an Acton function can compute the files from the project's own files,
use a derived module instead. A derived module is not committed, and every
build brings it up to date, so it can never be stale.

## The table in Build.act

The `generators` table in `Build.act` lists the generators of a project:

```python
generators = {
    "webui": (
        actor=tools.webui,
        description="Build the web UI with npm",
        inputs=["webui/src/", "webui/package.json"],
        outputs=["webui/build/"]
    )
}
```

- The name to the left of the colon is a string. It is what you type after
  `acton build`. It starts with a letter or an underscore and contains only
  ASCII letters, digits, underscores and hyphens.
- `actor` is the actor that produces the files: a module name followed by
  the name of an actor in that module, written without quotes, like
  `function` in an entry of `derived_modules`. `tools.webui` is the actor
  `webui` in the module `tools` of the project. The module can also be in a
  dependency or in the standard library.
- `description` is one line of text that `acton build --help` shows next to
  the name. It is optional.
- `outputs` lists the files and directories that the actor writes. At least
  one is required.
- `inputs` lists the files and directories that the actor reads and does
  not write. It is optional.

Paths are relative to the project root and use `/` as the separator. They
cannot contain `.` or `..` parts, cannot point into `out/`, which builds
write and which is not committed, and cannot be `generate.json`, which
`acton` reserves for later use.

These are errors when `Build.act` is read:

- two generators whose outputs overlap, since each would overwrite what the
  other wrote,
- a generator whose inputs and outputs overlap, since it would change its
  own inputs,
- generators that read each other's outputs in a cycle.

## The actor

The actor of a generator takes `env: Env` and nothing else. It can do
anything an Acton program can do: read and write files, start programs and
use the network. It ends the run with `env.exit`, and an exit status other
than 0 means that the generator failed.

This actor runs `npm ci` and then `npm run build` in the directory `webui`,
and stops at the first command that fails:

```python
actor webui(env: Env):
    """Build the web UI with npm"""
    commands = [["npm", "ci"], ["npm", "run", "build"]]
    var index = 0

    def done(p: Process, code: int, signal: int, out: bytes, err: bytes):
        if code != 0 or signal != 0:
            env.exit(1)
        else:
            run_next()

    def failed(p: Process, error: str):
        print("Cannot run the command:", error)
        env.exit(1)

    def run_next():
        if index == len(commands):
            env.exit(0)
        else:
            command = commands[index]
            index += 1
            print("Running", " ".join(command))
            env.process.run(command, done, failed, workdir="webui",
                            inherit_stdin=True, inherit_stdout=True,
                            inherit_stderr=True)

    action def __startup__():
        run_next()
```

`inherit_stdin`, `inherit_stdout` and `inherit_stderr` give each command
the standard input, output and error of the actor, so npm prints as it
runs, in colour on a terminal, and can ask questions. Without them, a
command gets pipes: `run` gives its output to `done` once it has exited,
and a program that checks for a terminal prints without colour and cannot
ask questions. See [Child processes](../environment/processes.md).

The actor runs in the project root. The environment variable `ACTON` holds
the path of the `acton` that runs the generator, for a script that needs
to run `acton` itself.

## Running generators

`acton build` followed by one or more generator names runs those
generators and nothing else:

```console
$ acton build webui
Generator webui: building the actor tools.webui
Resolving dependencies (fetching if missing)...
Generator webui: running in /home/me/app
Running npm ci
Running npm run build
```

For each generator, `acton` builds a small program that starts the actor,
and runs it with the standard input, output and error of `acton`. With
`--quiet`, `acton` prints none of its own lines. Every run starts the
actor, whether or not anything changed.

When you name several generators and one reads what another writes, the
one that reads runs second. Otherwise they run in the order of their names.
A generator is not run just because a named one reads its output: that
output is committed, so it is already there.

After the actor exits, each output path has to name a file, or a directory
that contains at least one file. As for the input paths of a derived
module, files below the directory whose names start with a dot do not
count.

The run stops at the first generator that fails, and `acton build` exits
with status 1. Ctrl-C stops the generator that is running and the run.
`acton` never deletes, moves or restores files of the project: whatever the
actor wrote before it failed stays, and version control has the committed
files.

`acton build --help` lists the generators of the `Build.act` in the current
directory, and shell completion offers their names:

```console
$ acton build --help
...
Steps in Build.act:
  webui  Build the web UI with npm
```

A generator name has no dot and no `/`, so `acton build` can tell it from a
source file. You cannot mix generator names and source files in one
command. Options that only make sense for a build of the project, such as
`--target`, `--watch`, `--root` and `--test`, are rejected next to a
generator name. `--release`, `--dep` and `--searchpath` apply to the build
of the generator's program.

If the module of the actor imports derived modules, `acton` brings them up
to date before it builds the program. Other derived modules are left alone,
so a generator can run while a derived module that embeds its output
cannot be built yet.

## A generator and a derived module

A derived module can embed the files that a generator writes. With the
generator `webui` above, this entry makes the module `webui_assets` from
the files below `webui/build/`:

```python
derived_modules = {
    webui_assets: (function=std.build.derive.embed_files,
                   inputs=["webui/build/"], args=(strip="webui/build"))
}
```

The two are connected only through the files below `webui/build/`.
`acton build webui` does not build the project, and the next `acton build`
picks up the new files. If `acton build --watch` is running, it rebuilds as
soon as the generator has written them.

Commit the output of a generator together with the change to its inputs:

```console
$ acton build webui
$ acton build
$ git add webui
$ git commit
```

Make sure that version control does not ignore an output path. A path that
git ignores is missing from a clone, and the build of the clone then stops
because the input path of the derived module names nothing.

A project whose tools produce the same bytes on every machine can check in
CI that the committed files are what the generator writes. The job needs
the tools of the generator:

```sh
acton build webui
test -z "$(git status --porcelain)"
```

## Trust

`acton build NAME` runs the actor of a generator with your rights and your
environment, including any tokens in it, with access to all your files and
to the network. It asks no question first. Read the `generators` table and
the actors it names before you run a generator of a project that you do
not trust.

A plain `acton build`, `acton test`, `acton fetch` and the language server
never run a generator, neither of the project nor of a dependency.
