# Actors

Actors are Acton's primary unit for state and concurrency.

If you are looking for the Acton answer to Rust-style lifetime
concerns, this is it: actors own mutable state, capabilities are passed
explicitly, and the runtime handles ordinary object lifetime.

<div class="beginner-content">
<p>If classes feel like objects that own data, actors are a useful way
to think about objects that own state and participate in concurrent
work. The actor body sets up its state when the actor is created,
<code>__startup__</code> runs once after that, and its methods run later
in response to calls.</p>
</div>

An actor combines:

- private state owned by one actor
- sequential execution inside that actor
- method-based communication with other actors
- a place to put mutable program state

```python
actor Greeter(name):
    def hello():
        print("hello from", name)

    action def __startup__():
        print("starting", name)

actor main(env):
    action def __startup__():
        greeter = Greeter("Acton")
        await async greeter.hello()

        env.exit(0)
```

The actor body declares the actor's state and its methods. The
initializers in the body run once, when the actor is created. They
compute values and may create other actors, but they do not loop,
change `var` state or wait for replies from other actors.

Code that does work when the actor starts goes in `__startup__`. It is
the first thing the actor runs after it has been created, and it can do
anything a method can do. `__startup__` takes no arguments and is
usually written `action def __startup__():`.

<div class="advanced-content">
<p>Actors are also where several Acton-specific language pieces meet:
<code>var</code>, <code>await</code>, <code>async</code>,
<code>after</code>, capability passing, and effectful APIs. The main
guarantee is actor-local sequentiality: state changes happen one
handled message at a time inside that actor.</p>
</div>

## What to read next

- [Actor inheritance](actors/inheritance.md) for parent actors, overrides,
  and abstract actors
- [Root Actor](actors/root.md) for the entrypoint pattern
- [Lifetime](actors/lifetime.md) for how actors stay alive
- [Attributes](actors/attributes.md) and [`self`](actors/self.md) for
  actor state
- [Actor methods](functions/actor_methods.md), [Sync Method
  calls](actors/sync_method_call.md), and [Async Method
  calls](actors/async_method_call.md) for communication
- [Concurrency](actors/concurrency.md), [Control flow in an async actor
  world](control_flow/actors.md), and [after / sleep](control_flow/after_sleep.md)
  for concurrent behavior
- [Cleanup](actors/cleanup.md) for best-effort finalization
