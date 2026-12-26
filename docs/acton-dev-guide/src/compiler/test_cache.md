# Test result cache

Acton caches test results using per-name implementation hashes to decide when a
test must be rerun. The cache is stored in `out/test/cache.json` and is updated
after each `acton test` run.

## Run context hash

Each run computes a context hash that captures inputs that affect test behavior
without changing source code:

- compiler version (`acton` version string)
- target triple
- optimize mode
- test mode (run/perf)
- test runner arguments (iteration and timing limits)
- the `build_options` of `Build.act`
- the `ACTON_` and `GC_` environment variables, which the RTS and its garbage
  collector read at startup (`testRunEnvironment`), except `ACTON_GC_CHECK`,
  which the runner sets from `--gc-check`
- the compile options besides target and optimize mode that change the test
  binary: `--cpu`, `--db`, `--static`, `--no-threads` and `--no-dbp`
- for each Zig dependency of the project and of its Acton dependencies, a hash
  of its declaration and, for one at a local path, of the paths, sizes and
  modification times of its files (`zigDependencyStamps`); the directories that
  Zig writes, hidden entries, and the `out/`, `snapshots/` and `src/`
  directories of an Acton project inside the dependency's tree are left out

The context hash is SHA-256 over the JSON-encoded context record. A context
without build options, environment, build flags or Zig dependencies encodes as
before those fields existed, so the results that earlier caches hold for it
stay valid.

## Per-test hash

Each test’s run hash is SHA-256 over:

```
implHash || depsHash || contextHash
```

Where `implHash` is the per-name implementation hash from the module's `.tydb`
header. `depsHash` is a hash of the test’s current implementation dependencies
(`implDeps`), resolved to their latest impl hashes via the `.tydb` headers on the
search path. Test name resolution uses the `.tydb` name hash map, and applies
simple fallbacks for generated actor wrappers:

- try the test name as-is
- if it ends in `_wrapper`, try the name without the suffix
- if it begins with `_test_`, try the name without the prefix

If no implementation hash can be resolved, the test is always rerun.

## Cache format

The cache file is JSON:

```
{
  "version": 1,
  "context": { ... },
  "tests": {
    "module:testName": {
      "runHash": "...",
      "implHash": "...",
      "result": { ... }
    }
  }
}
```

The `result` payload mirrors the test runner’s result fields (success/exception,
failures/errors, iterations, and duration).

## Behavior

- If the cached run hash matches the newly computed run hash, the test is
  normally skipped and its cached result is used.
- Snapshot tests add one more guard: a cached result is only reused when the
  `snapshots/output/...` file exists, the current expected snapshot file has
  the same size as that output file, and the expected snapshot has an older
  modification time. If the output file is missing, the expected file changed
  or disappeared, or the metadata does not prove it is older than the last
  produced output, the test is rerun.
- With `--no-cache`, cached results are ignored and all selected tests are run;
  their results are stored and replace the cached ones.
- Cached failures and errors still contribute to the overall test exit code.
- By default, cached successes are hidden from output; cached failures/errors
  are still shown. Use `--show-cached` to include cached successes.
- Snapshot expected updates are written only for tests executed in the current run.
- Snapshot outputs are written for reported tests (cached results reuse cached output).
