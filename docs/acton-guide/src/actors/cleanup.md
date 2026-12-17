# Cleanup / Finalization

It is possible to run special code when an actor is about to be garbage
collected. This is mainly for actors that manage outside resources and
need a best-effort final step when they become unreachable.

Define an actor action called `__cleanup__` and the runtime will
schedule it when garbage collection notices that the actor is no longer
reachable. There is no hard guarantee when `__cleanup__` will run, and
it can take more than one collection round before all finalizers are
handled.

<div class="advanced-content">
<p>Cleanup hooks are intentionally weakly timed. They are useful for
best-effort resource cleanup at the boundary to the outside world, but
they are not a substitute for explicit shutdown protocols when a system
needs deterministic release or ordering.</p>
</div>

Source:
```python
actor Foo():
    action def __cleanup__():
        print("Cleaning up after myself...")

actor main(env):
    def collect():
        env.rts.gc()

    def stop():
        env.exit(0)

    action def __startup__():
        for i in range(20):
            Foo()

        after 0: collect()
        after 0.1: stop()
```

`main` keeps no reference to the `Foo` actors, so they are garbage right
away. `env.rts.gc()` runs a full garbage collection, which finds them, so
the example does not have to wait until the program has allocated enough
memory for a collection to start by itself.

Output:
```sh
Cleaning up after myself...
Cleaning up after myself...
Cleaning up after myself...
Cleaning up after myself...
Cleaning up after myself...
Cleaning up after myself...
Cleaning up after myself...
Cleaning up after myself...
Cleaning up after myself...
Cleaning up after myself...
Cleaning up after myself...
Cleaning up after myself...
Cleaning up after myself...
Cleaning up after myself...
Cleaning up after myself...
Cleaning up after myself...
Cleaning up after myself...
Cleaning up after myself...
Cleaning up after myself...
Cleaning up after myself...
```
