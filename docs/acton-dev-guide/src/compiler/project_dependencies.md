# Project Dependencies

Acton has two different dependency layers during a build:

- Acton package dependencies from `Build.act` `dependencies`
- Zig package dependencies from `Build.act` `zig_dependencies`

They are related, but they do not participate in the build in the same way.

## Discovery and fetch

Project discovery only follows Acton package dependencies. It lives in
`Acton.Project`: `discoverProjects` walks the dependencies from the root
project, reading each `Build.act` with `loadBuildSpec` and applying the `--dep`
overrides to it (`loadOverriddenSpec`), and `resolveFollows` then binds the
`follows` declarations. Those edges determine the project graph used for module
ordering, cache reuse, import visibility, and type-check planning.

Archive dependencies may select a project using `subdir`. Project discovery
uses the selected directory as the root for the project's configuration,
sources, outputs, and relative dependencies. The fetched directory layout
remains intact, so projects can refer to siblings using local paths. Explicit
local paths and `--dep` overrides take precedence over `subdir`. Generated Zig
inputs use the same selected project roots.

Concrete path and archive declarations determine version selection. A
declaration such as `"seeds": (follows="garden.seeds")` contributes no
root pin or version choice: after concrete dependency resolution and
fingerprint deduplication, it points to the selected target of that dependency
path. References are resolved in each declaring project's dependency scope;
relative concrete paths retain their original declaring project as their base.
Following chains are allowed, while missing targets and reference cycles fail
before compilation.

Zig dependencies are not Acton project edges. They do not contribute modules to
the import graph and they are not used for project discovery.

Fetch still needs them, though. `fetchDependencies` in `Acton.Fetch` walks
every reachable Acton project and downloads or copies both that project's
package dependencies and its zig dependencies before later compile planning uses
them. The walk applies root pins and `--dep` overrides but does not deduplicate
by fingerprint, so every version of a package is fetched.

## Acton import prefixes

Each directly declared Acton dependency contributes modules under the name used
by its consumer. A dependency entry named `foo` therefore exposes that
dependency's modules under the `foo` import prefix:

| Source file in dependency project `foo` | Stored module | Import from a consumer |
| --- | --- | --- |
| `src/lib.act` | `foo.lib` | `import foo` |
| `src/bar.act` | `foo.bar` | `import foo.bar` |
| `src/a/b.act` | `foo.a.b` | `import foo.a.b` |
| `src/foo.act` | `foo.foo` | `import foo.foo` |

The `src/lib.act` case is the package-root alias for dependency imports.
Consumers should import it as `foo`; the resolver maps that import to the
stored `foo.lib` module.

Currently, dependency entries must use the same name as the dependency
project's `name` field. The import-prefix rule is still described in terms of
the dependency entry name so the docs continue to match the public model when
separate dependency aliases are supported.

Source imports must refer to the current project's modules, its directly
declared dependencies, or system modules. Following declarations count as
direct declarations. This check also applies when compilation reuses cached
interfaces; removing a declaration must not leave its imports available.

What an import names can change while the importing source stays the same. A
module of the importing project shadows every other module of that name, so
adding `src/foo.act` turns `import foo` from the dependency `foo` to the local
module, and removing it turns the import back. Declaring or dropping a
dependency does the same. A cached interface therefore records each import as
the source writes it, together with the module of the build that it named, if
any. A bare dependency import `foo` is recorded as `foo` naming `foo.lib`, and a
full `foo.lib` as `foo.lib` naming `foo.lib`. Discovery resolves the written
imports of every module the same way, whether they come from a cached interface
or from a source (`providerOf` in `Acton.Compile`). A cached interface whose
imports no longer name what it recorded is not used, and its module is compiled
from its source (`importsAsRecorded`). The import policy above is checked on
the written imports too.

The compiler still needs the complete transitive interface closure to resolve
types appearing in dependency APIs and to generate code. Internal interface
loading therefore retains access to transitive projects. This access does not
authorize a source import from an undeclared package.

## Generated `build.zig` inputs

`acton build` generates a `build.zig` and `build.zig.zon` for the current
project in `compiler/acton/Main.hs`. They are written to `out/zig/` in the
project, not to the project root, and zig is invoked with
`--build-file out/zig/build.zig`. Zig treats the directory holding
`build.zig` as the build root, so the builder template
(`builder/build.zig`) resolves the project root two levels up and takes all
project paths, such as the generated C sources under `out/types`, from there.
Paths in `build.zig.zon` are relative to `out/zig/`, and an Acton package
dependency points at that package's `out/zig/` directory. Projects shipped in
the Acton distribution (base, std) keep their checked-in build files at their
root.

At that point Acton combines:

- direct package dependencies of the current project
- transitive package dependencies reachable through package dependencies
- direct zig dependencies of the current project
- transitive zig dependencies from all reachable Acton projects

Transitive zig dependencies are flattened into the consuming project's generated
Zig manifest because the generated build may need to link their declared
artifacts directly.

### Example: one wrapper package

Conceptually, a root project might look like this:

```text
root
└── package dep "lmdb" -> acton-lmdb
    └── zig dep "lmdb" -> raw LMDB zig package
```

That means the root project imports an Acton package named `lmdb`, while that
package in turn links against a zig package also declared as `lmdb`.

The generated root `build.zig.zon` needs both of them as sibling entries, so
Acton emits separate local names:

```zig
.dependencies = .{
    .acton_pkg_lmdb = .{ ... },   // Acton package dep
    .acton_zig_lmdb = .{ ... },   // underlying zig dep
},
```

The Acton package keeps the user-facing name `lmdb` in `Build.act` and imports.
Both entries get internal aliases in the generated Zig dependency table.

## Local Zig names

Zig dependency names are only local aliases inside one generated
`build.zig.zon`. They are not global identities across the whole dependency
tree.

Acton assigns separate internal names when rendering build metadata:

- package dependencies get generated names with an `acton_pkg_` prefix
- zig dependencies get generated names with an `acton_zig_` prefix
- if multiple distinct zig dependencies would reuse the same local name, Acton
  appends a numeric suffix

This means an Acton package dependency named `lmdb` can coexist with a zig
dependency also declared as `lmdb`, and two different transitive zig packages
that both use the local name `shared` can still appear together in one
generated manifest. The prefixes also prevent packages such as Acton's `std`
from shadowing Zig's builtin modules.

### Example: colliding transitive zig names

Consider this project graph:

```text
root
├── package dep "dep_a"
│   └── zig dep "shared" -> zig_common
├── package dep "dep_b"
│   └── zig dep "shared" -> zig_common
└── package dep "dep_c"
    └── zig dep "shared" -> zig_other
```

All three zig dependencies are named `shared` in their own local `Build.act`,
but once they are flattened into the root manifest they become siblings.

The generated root `build.zig.zon` therefore looks conceptually like:

```zig
.dependencies = .{
    .acton_pkg_dep_a = .{ ... },
    .acton_pkg_dep_b = .{ ... },
    .acton_pkg_dep_c = .{ ... },
    .acton_zig_shared = .{ ... },     // zig_common
    .acton_zig_shared_2 = .{ ... },   // zig_other
},
```

There is no `.acton_zig_shared_3`, because `dep_a` and `dep_b` refer to the
same zig package identity and are deduplicated before local names are assigned.

## Deduplication

Before assigning local zig names, Acton deduplicates zig dependency references
by resolved identity plus Zig build options.

Today that identity is derived from whichever source locator is present:

- rebased path plus options
- content hash plus options
- URL plus options

When two references resolve to the same identity, Acton emits one local zig
dependency entry and merges the requested artifact names. When the identities
differ, both dependencies stay present and receive separate local aliases.

So collisions only matter among sibling entries in one generated
`build.zig.zon`, and only after deduplication has decided whether two
references are really the same package instance.

### Example: same package, different options

Options are part of the zig dependency identity. So this conceptual tree:

```text
root
├── package dep "tls_a"
│   └── zig dep "mbedtls" -> same package, options { .pic = true }
└── package dep "tls_b"
    └── zig dep "mbedtls" -> same package, options { .pic = false }
```

still produces two sibling zig entries in the root `build.zig.zon`, because
the Zig build instances are not interchangeable:

```zig
.dependencies = .{
    .acton_pkg_tls_a = .{ ... },
    .acton_pkg_tls_b = .{ ... },
    .acton_zig_mbedtls = .{ ... },     // options { .pic = true }
    .acton_zig_mbedtls_2 = .{ ... },   // options { .pic = false }
},
```

## Practical debugging rules

- Import or type-check failures are usually about Acton package discovery, not
  zig dependencies.
- Linker or `b.dependency(...)` lookup failures are usually about generated
  `build.zig` and `build.zig.zon` contents.
- Root dependency pinning and `--dep` overrides apply to Acton package
  dependencies, not zig dependencies.
