# Naming

Acton has naming rules and conventions. Some are enforced by the
compiler, and some are conventions that keep larger programs readable.

## Functions

Use lower-case words with `_` between them.

- `parse_user`
- `load_config`
- `send_report`

Function names should describe what the function does.

## Callbacks

A callback has two names: the parameter that receives it, and the
function that you give to it. Use a different form for each.

- Name the parameter `on_` and the event in its base form:
  `on_connect`, `on_receive`, `on_error`.
- Name the function for the event in the past tense: `connected`,
  `received`, `failed`.

Only parameters start with `on_`. Then `on_connect=connected` names two
different things, and a call to `on_connect(...)` always runs the
function that the caller gave.

```python
import net

actor main(env):

    def connected(c):
        c.write(b"hello\n")

    def received(c, data):
        print("Received", data)

    def failed(c, msg):
        print("Connection failed:", msg)

    proc def __startup__():
        connect_cap = net.TCPConnectCap(net.TCPCap(net.NetCap(env.cap)))
        client = net.TCPConnection(connect_cap, env.argv[1], int(env.argv[2]),
            on_connect=connected, on_receive=received, on_error=failed)
```

- Some callbacks also get an error. The past tense tells that the
  operation came back, not that it succeeded. Examine the error first.
- When one scope has more than one callback for the same event, put the
  subject first: `client_connected`, `server_connected`.
- Words such as `connected`, `closed` and `failed` are also good names
  for state. A callback and a variable in the same scope need different
  names. Add a subject to the callback: `client_closed`.
- A callback that does only one thing can have the name of that thing:
  `on_stdin=interact`.
- A base class can call a method that each subclass implements. That
  method works like a parameter, so its name starts with `on_`:
  `on_request`.

## Actors and classes

Use `PascalCase` with two or more alphanumeric characters.

- `HttpServer`
- `OrderBook`
- `FileCache`

Do not use a single upper-case letter for a class or actor name. Those
names are reserved for type variables.

## Type variables

Type variables use a single upper-case letter, optionally followed by
digits.

- `A`
- `T1`

Use them for generic code, not for ordinary domain concepts. If a name
describes a real thing in the program, make it a normal type or actor
name instead.

## Modules and files

Module names come from file paths, so filename choice matters. Use
short, lower-case names and let the import path reflect the structure of
`src/`. For example, `src/a/b.act` is imported as `import a.b`.

When a project is used as a dependency, the dependency name is added to
the front of that path. A dependency named `foo` exposes `src/lib.act`
as `import foo` and `src/a/b.act` as `import foo.a.b`. Currently, the
dependency name must match the dependency project's `name`.

Naming is part of API design. In Acton, a module name, an imported
symbol, and a type name often appear together, so keeping them short and
predictable reduces noise in the code. This matters even more once a
project has several modules and cross-module dependencies.

## Private names

A leading `_` is the usual marker for implementation details that
should not be treated as part of the public surface. Use it for names
that are only meant to be used inside one module or actor.

## Practical guidance

<div class="beginner-content">
<p>Good names make code easier to split into modules, and they make
imports easier to read. If a name feels awkward at the call site, it is
usually worth changing before the code grows.</p>
</div>

- Prefer names that describe what a thing is or does.
- Use the same word for the same concept across modules.
- Avoid abbreviations unless they are standard in your domain.
- Make helper names specific enough that call sites read naturally.
