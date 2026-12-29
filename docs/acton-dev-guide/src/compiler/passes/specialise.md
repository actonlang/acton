# Numeric specialisation

[Lambda lifting](lambda_lift.md) leaves polymorphic functions with explicit
witness parameters. Before [Boxing](boxing.md), `Acton.Specialise` can
make private copies of a function for concrete element types. For example,

```acton
def dot[A(ArrayElement, Times[A], Eq)](a: array[A], b: array[A]) -> A:
    s: A = Plus.__zero__()
    for i in range(len(a)):
        s = s + a[i] * b[i]
    return s
```

The defining module keeps the original function and its calling convention.
It also compiles a worker for `int` and one for `float`. A caller in another
module supplies the usual witnesses, even when it is itself polymorphic.
For `dot`, the public C and Zig headers declare only the generic entry point.
The C generator makes the workers `static`. With `--zig-codegen`, the Zig
generator emits private functions in the same `.zig` module as `dot`.

## Selection

The first version considers ordinary top-level pure and mutating functions
with one type variable of kind Type and any number of length variables.
The lifted body must have a loop and an indexing witness for the element
type. The element must require `ArrayElement` and `Plus` or `Times[A]`.
An additional `Eq` constraint is supported. A further constraint, such as
`Show`, leaves the function generic. The pass looks for these features in
the function body without estimating how often the element operations run.

Only positional parameters with known representations qualify. An element
argument or result can cross the boundary through unboxing or boxing.
Other arguments and results must keep their representation. In particular,
a substitution that changes a parameter to the unboxed eight-float
representation is skipped. Length witnesses stay in their original order,
so different dimensions use the same worker.

## Dispatch and fallback

The pass records the canonical builtin witnesses for each worker. Both code
generators use this plan to compare witness pointers at function entry.
Only after all checks succeed does it unbox element arguments and call the
worker. A mismatch continues into the original polymorphic body, including
the supplied implementations of arithmetic and indexing.

Workers pass through Boxing and [Loop optimisation](loop_opt.md) with
concrete types. Each cloned range iterator has its own identity so the
workers and generic body cannot share a loop plan accidentally. Both C and
Zig backends keep their ordinary bounds checks and floating-point rules.
A failed loop guard selects the checked loop within the worker. This is
independent of the earlier witness check.
