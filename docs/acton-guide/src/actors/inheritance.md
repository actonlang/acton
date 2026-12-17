# Actor inheritance

An actor can inherit another actor's attributes and methods. The child is
also a subtype of its parent, so a child instance can be used wherever a
parent instance is expected. A child instance has one actor identity and
message queue. Both inherited and newly defined methods operate on its
state.

## Declaring a parent

Write the ancestry after the constructor parameters, separated by `<`.
For a concrete parent, supply its constructor arguments there:

```python
actor CounterView:
    add: action(int) -> int

    def tick() -> int:
        return add(1)

actor Counter(start: int) < CounterView:
    var count = start

    def add(amount: int) -> int:
        count += amount
        return count

    pure def initial() -> int:
        return start

actor ScaledCounter(start: int, scale: int) < Counter(start + 1):
    def add(amount: int) -> int:
        return Counter.add(amount * scale)

    pure def requested() -> int:
        return start

actor main(env: Env):
    counter = ScaledCounter(10, 2)
    view: Counter = counter

    def __startup__():
        assert counter.requested() == 10
        assert view.initial() == 11
        assert view.tick() == 13
        env.exit(0)
```

Parentheses around the ancestry are optional:
`actor ScaledCounter(start: int, scale: int) < (Counter(start + 1)):`
has the same meaning.

Every actor ultimately inherits the built-in abstract actor `Actor`.
Omitting the ancestry, or writing `< ()`, selects `Actor` as the base.
Writing `<` without a following base or `()` is a syntax error.

Actor inheritance is single inheritance. A regular class cannot be an
actor's base. Although the ancestry syntax accepts a list of bases,
multiple actor bases and direct protocol conformance are not supported.

## Inherited members and overriding

Inside a child actor, inherited attributes and methods are available by
their ordinary names, including private members. Public members remain
available through an actor reference; inheritance does not expose private
state to other actors.

Constructor parameters belong to the actor declaration that introduced
them. They remain available to that actor's methods, but do not enter a
child's scope. In the example, `Counter.initial` retains the parent's
`start`, whose value is `11`, while `ScaledCounter.requested` uses the
child's `start`, whose value is `10`. To expose a constructor argument to
children, bind it to an attribute in the parent.

Defining a method with an inherited name overrides it. Calls through an
actor reference and bare calls from inherited methods select the child's
override. Thus the `tick()` inherited from `CounterView` calls
`ScaledCounter.add()`.
Overrides must satisfy the inherited method's type. Attribute overrides
must preserve their types and whether they are constants or mutable state.

To invoke an ancestor's implementation explicitly, qualify the method
with that actor's name, as in `Counter.add(amount * scale)`. The current
actor is the implicit receiver; do not pass `self`. This is a local call
on the same actor. Such a reference is only valid inside a descendant
actor and must select a method with an implementation. It can also be
stored or passed as a callback.

## Abstract actors

An actor is abstract while any required attribute or method lacks an
implementation. It can provide shared initialization and method implementations
for its descendants, but cannot be instantiated itself. Omitting the
constructor parameter list makes an actor unconditionally abstract, even if it
implements every member. Thus `actor Example():` can be instantiated when it is
complete, while `actor Example:` cannot.

An abstract actor can declare required attributes and method signatures,
and provide default method implementations. In the example, `CounterView`
requires the action `add` and provides the default method `tick`. `Counter`
implements `add` and inherits `tick`. A signature such as `title: str` would
instead require an attribute.

An abstract child may leave requirements unimplemented; a concrete child
must implement every remaining requirement before it can be instantiated.
Abstract actors themselves cannot be instantiated.

Abstract actors may initialize constants and state variables, and may inherit
abstract or concrete actors. Initializers run for each concrete descendant's
instance, in ancestor-first order, just as for concrete parents:

```acton
actor Accumulator(initial: int):
    var total = initial
    apply: action(int) -> int

    def add(amount: int) -> int:
        total = apply(amount)
        return total

actor Sum(initial: int) < Accumulator(initial):
    def apply(amount: int) -> int:
        return total + amount
```

`Accumulator` is abstract because `apply` has no implementation. `Sum(0)`
initializes its inherited `total` to zero and supplies `apply`.

Use a constructor application such as `Accumulator(initial)` for a parent
with initializer parameters, even when that parent is abstract. A parent
declared without a parameter list still uses a bare base name such as
`CounterView`.

## Final actors

An actor marked `@final` cannot be inherited from. Put `@final` on the
line before `actor`:

```python
@final
actor Ticker(start: int):
    var count = start

    def tick() -> int:
        count += 1
        return count


actor FastTicker(start: int) < Ticker(start):    # error: Cannot inherit from final actor Ticker
    def tick() -> int:
        return Ticker.tick() + 1
```

A final actor can itself inherit from another actor.

## Type parameters

Actors can have [type parameters](../types/generics.md). A child supplies
the parent's type arguments before its constructor arguments. For example,
a parent declared as `actor GenericParent[T](x: T):` can be selected with
`< GenericParent[int](item)` in the child's declaration.

The same type-argument syntax applies to abstract bases. A base declared without
a parameter list takes no constructor call. Protocol bounds on type parameters work as they do for
classes: the child's declared bounds must justify the parent's bounds.

## Initialization and startup

Constructing a child allocates one actor. The parent constructor arguments
are evaluated, the parent is initialized, and then the child's declarative
bindings are evaluated. This repeats through the ancestry, so inherited
attributes are initialized before the child's bindings. The usual
initialization-safety checks still apply to `self` and callbacks referring
to the actor under construction.

After successful construction, the runtime automatically schedules one
`__startup__()` message for the new actor. Startup is an ordinary inherited
and overridable method, with signature `action() -> None`. If a child
inherits its parent's implementation, that implementation runs. If the
child overrides it, only the override is scheduled; call
`Parent.__startup__()` inside the override when the parent's startup work
is also needed. The built-in `Actor` supplies a no-op default.

Startup runs asynchronously, outside the construction transaction. Do not
call it explicitly in the declarative body, and do not assume it has
finished when the constructor returns.
