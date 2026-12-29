# Acton Projects

Besides compiling individual `.act` files, it is possible to organize Acton code into an **Acton Project**, which is suitable once you have more than one `.act` source code file.

Use `acton` to create a new project called `foo`:
```console
acton new foo
```

Output:
```console
Created project foo
Enter your new project directory with:
  cd foo
Compile:
  acton build
Run:
  ./out/bin/foo
```

## Description

Use `acton build` to build a project. The current working directory
must be the project directory or a sub-directory to the project
directory. `acton` will discover all source files and compile them
according to dependency order.

Add a `main` actor to any source file directly under `src/` to produce an executable binary. For example, if `src/hello.act` contains a `main` actor, it will produce `out/bin/hello` using `main` as the root actor.

Projects and modules work together: `src/` defines the local module
tree, while `Build.act` defines the project identity and its external
dependencies. See [Modules](modules.md) for local source layout and
[Package Management](package_management.md) for remote dependencies and
override behavior.

When another project depends on this project, the dependency name in the
consuming project's `Build.act` becomes the import prefix. A dependency
named `foo` exposes this project's `src/lib.act` root module as
`import foo`, and exposes `src/parser.act` as `import foo.parser`.
Currently, the dependency name must match this project's `name`.

## API documentation

`acton build` generates an HTML index at `out/doc/index.html`. Run
`acton doc` anywhere in the project to open it. On a module page,
follow a type name to its definition in the project. Types from
dependencies and system libraries appear as plain text. Hover over a
generic type or focus it with the keyboard to see its constraints and
highlight the other uses of that type parameter.

To read one module in the terminal or save it in another format, pass
its source file. If Acton needs type information for an imported package,
it fetches the project dependencies and type checks the module and its
imports. For imports from the same project, run `acton build` first.

```console
acton doc -t src/hello.act
acton doc --md src/hello.act -o hello.md
acton doc --html src/hello.act -o hello.html
```

The terminal uses its own palette by default. When `COLORTERM` reports
true color and `COLORFGBG` identifies a light or dark background, Acton
uses the corresponding HTML colors. Use `--color always` to keep colors
when piping output. Setting `NO_COLOR` disables them.

Start a module or declaration with a docstring to describe it. Acton
removes the common indentation from continuation lines and keeps any
extra indentation inside examples.

```python
def identity[T](value: T) -> T:
    """Return the argument unchanged.

    Example

        identity(42)
    """
    return value
```

## Build configuration and lineage

Projects must include a `Build.act` file. Two common fields are `name` and `fingerprint`, where the fingerprint captures the project’s **lineage**:

```python
name = "hello"
fingerprint = 0x1234abcd5678ef00
```

`name` and `fingerprint` are required for Acton projects. Acton validates that the fingerprint matches the name’s lineage prefix. A mismatch indicates a rename or a fork, so the build fails and tells you to generate a new fingerprint for the new name. If either field is missing, the build fails with guidance to add it.

## Application build options

Use `build_options` in `Build.act` to configure application builds, including
garbage collector tuning. See [Application build options](compilation/build_options.md)
for the available settings and how they apply to dependencies.
