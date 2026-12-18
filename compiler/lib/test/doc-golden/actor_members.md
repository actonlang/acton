# `actor_members`: Actor members

The documentation lists the constants, attributes and methods of an actor.
A member without an annotation shows the type that the type checker gave it.



## *actor* `Greeter`(name: *str*)

Greets by name

**Public Constants:**

- `greeting`: *str*

**Internal Attributes:**

- `count`: *int*

**Methods:**

- `greet`(punctuation: *str*) → *str*

  Count a greeting and return it
- `reset`()

  Start counting from zero
- `configure`(**options)

  Take options by keyword