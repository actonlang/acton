# Testing

Testing your code is a really good idea! While Acton's type system allows interfaces to be precisely defined, it is imperative that the behavior of a function or actor is tested!

Test functions and test actors are automatically discovered by the compiler. Run tests with `acton test`. Import the testing module and name your test functions or actors starting with `_test_`. The type signature should match the test intended test category. Use the assertion functions available in the testing module. Here is a simple unit test:

Source:
```python src/ut.act
import testing

def _test_simple():
    testing.assertEqual(1, 1)
```

Run:
```sh
acton test
```

Output:
```sh
Building project in /home/user/foo
  Compiling example.act for release
   Finished compilation in   0.016 s
  Final compilation step
   Finished final compilation step in   0.437 s

Tests - module example:
  simple:                OK: 1523 runs in 50.001ms

All 1 tests passed (0.604s)

```

There are 4 kinds of tests
- **unit tests**
  - small simple tests of pure functions
- **synchronous actor tests**
  - involving one or more actors, returning results synchronously
- **asynchronous actor tests**
  - involving actors but use asynchronous callbacks for return values
- **environment tests**
  - similar to async actor test in that a callback is used for the return value
  - these tests have access to the full environment via the `env` argument and can thus communicate with the outside world
    - this is a source of non-determinism so be mindful of this and try to avoid non-deterministic functions to the largest degree possible
  
When possible, strive to use unit tests rather than actor based tests and strive to avoid env tests.

For snapshot-based assertions, see [Snapshot testing](testing/snapshot.md).

Use `acton test perf` to measure tests with warmup and fresh performance
measurements. Use `for scale in t.loop():` to measure a region while excluding
setup and teardown; ordinary testing runs its body once at scale 1. Use
`acton test scale` to explore growth automatically across increasing workloads.
See [Performance testing](testing/performance.md) for the lifecycle and examples.

## Cached test results

The Acton test runner caches test results which means that repeated invokations of `acton test` might not actually (re)run tests. Cached failures and errors are still shown by default, so you never miss a failing test. Cached successes are hidden unless you pass `--show-cached`. Pass `--no-cache` to force all selected tests to run, even if cached results exist; their new results replace the cached ones. A test that draws from [`t.random`](testing/random.md) runs every time, with new seeds.

This means that the developer experience for test driven development is great even for project with a very large amount of tests as the content hash driven test runner only recompiles and reruns tests that are actually affected by a change.

Note that test input need to be contained within .act source code files in order for the compiler to consider them part of the content hash. You cannot use external .txt files or similar as input to test functions, since the compiler won't consider those parts of the implementation. The C code of a module's `NotImplemented` functions counts as well: its `.ext.c` file and the project files that the `.ext.c` includes. Also see [incremental compilation](compilation/incremental.md) for more details on content hashing and how it applies to testing.

Snapshot tests are the main exception: even when the test code hash matches the cache, `acton test` still checks the expected snapshot file on disk against the cached `snapshots/output/...` metadata. If the output snapshot is missing, the expected file changed, or Acton cannot cheaply prove the expected file is older than the last produced output, the test is rerun instead of trusting the cached result.

## Build timings

Use `acton test --timing` (also with `--watch`) to see wall times for compile planning, Acton compilation, build preparation, Zig build, and test execution/cache handling. `acton build --timing` reports the same compilation and build phases.

Zig's build summary shows which libraries and executables were rebuilt or cached. Each build step includes its C compilation and linking; steps can run in parallel, so their durations do not add up to the overall Zig build time. Quiet and JSON output omit timing details.

## Module Filtering

You can run tests from specific modules using the `--module` flag:

```sh
acton test --module foo --module bar
```

This compiles the selected modules and their imports, and runs tests from `foo` and `bar`.

Use `--name` to select tests by an anchored regular expression matching either the raw name (such as `_test_simple`) or its displayed name (`simple`). Repeat the option to select several patterns:

```sh
acton test --name simple --watch
acton test --module foo --name 'parse_.*'
```

Name selection also limits compilation to modules that may contain matching tests and their imports. Add `--timing` to see how long source selection takes. Tests within a selected module share its compiled code; imported test modules are compiled as dependencies but do not get test executables unless selected themselves.

Test builds follow the selected source files and their imports, and ignore the project's `libraries` groups in `Build.act`. This also applies when running all tests without selection flags. Application builds continue to honor those groups and their configured linkage.

`acton test --watch` waits for successful compilation and linking before running tests. If another edit interrupts a build or test run, the next run includes tests affected by both edits. Stopping watch mode also stops its compiler and test subprocesses.

Watch mode, in `acton test --watch` as in `acton build --watch`, reacts to more than `.act` files. Saving an `.ext.c` file rebuilds its module, and runs the tests of that module and of the modules that import it. Saving any other file under `src/`, such as a header that an `.ext.c` includes, rebuilds the project and runs every selected test whose cached result no longer applies. The files that editors leave next to the files they save, such as swap and backup files, are ignored. Outside `src/`, watch mode reacts to the files that a module embeds with `embed` and to the input files of the [derived modules](compilation/derived_modules.md): saving such a file, or creating one that was missing, rebuilds the project and runs every selected test whose cached result no longer applies. An input file is a file that `inputs` of an entry of `derived_modules` names, or a file below a directory that it names. Below such a directory, a file whose name starts with a dot, a file below a directory whose name starts with a dot, and a `--tydb` copy are no input files and are ignored. Every other file outside `src/` is ignored, even one that an `.ext.c` includes: save the `.ext.c` or build to pick up a change there. The `src/` directories and `Build.act` files of the project's local dependencies, which a path dependency or `--dep` names, are watched as well, and so are the files that their modules embed and the input files of their derived modules.

## Runtime worker threads

Test processes use the runtime's default number of worker threads: one per CPU
core, and at least four. Use `--rts-wthreads` to run every test process with a
fixed number instead, for example to check that tests pass with a single worker
thread:

```sh
acton test --rts-wthreads 1
```

The option works the same way with `acton test perf`, `acton test scale` and
`acton test stress`. A cached result is only reused by a run with the same
number of worker threads.

## Slow tests

Tests that need more time can declare a timeout in seconds on their test context:

```python
import testing

actor SlowTester(t: testing.AsyncT):
    action def __startup__():
        t.timeout(60.0)
        after 5.0: t.success()
```

`timeout()` is available on `SyncT`, `AsyncT`, and `EnvT`. Call it at the start,
before setup or launching work. It returns after the runner has applied the
request. Unit tests normally take no context argument;
a function that needs a timeout can take `t: testing.SyncT`.

The deadline covers the whole run of that test, including setup and repeated
invocations. Time is counted from the original test start. Requests only extend
the deadline: repeated calls do not reset the clock or add time, and a longer
runner timeout stays in effect. An unlimited run (`--max-time 0`) remains
unlimited. The duration must be positive and finite; invalid values raise
`ValueError`.

This changes the watchdog deadline. Iteration limits, the repetition budget set
by `--min-time` and `--max-time`, and the performance budget set by `--time` keep
their existing behavior. A test can therefore allow 60 seconds to finish while
ordinary tests continue using the default timeout.

## Capability-gated tests

Some tests depend on external capabilities (for example network services, hardware, or system setup). In tests that receive a test context argument (`t`), use `t.require(...)` and pass available capabilities with `--tag`:

```python
import testing

def _test_external_service(t):
    t.require("external-service")
    # test logic that depends on external-service being available
```

Run with capabilities:

```sh
acton test --tag external-service
```

If the required capability is not enabled, the test is marked as skipped.
Capabilities are runtime environment signals used by `t.require(...)`; they are not a pre-test selection/filter mechanism. This applies to test context objects like `SyncT`, `AsyncT`, and `EnvT`.

You can also skip explicitly:

```python
def _test_todo(t):
    t.skip("not implemented yet")
```
