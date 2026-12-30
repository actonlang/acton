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

The pass considers top-level pure and mutating functions with one element
type variable `A` of kind Type and any number of length variables. It
requires `ArrayElement`. The optional constraints are `Eq`, `Ord`, `Plus`,
`Times[A]` and `Minus`. Other constraints, including `Div` and `Show`, leave
the function generic.

For instance, copying elements needs no arithmetic on `A`.

```acton
mut def copy_n[A(ArrayElement)](dst: array[A], src: array[A], n: int):
    for i in range(n):
        dst[i] = src[i]
```

Using `len(src)` in place of `n` requires `Eq` as well. The `array` type
provides `Collection` through its `Container` extension, which requires
equality on the element type.

For each of `int` and `float`, the pass looks for an operation on `A` that
Boxing can unbox in a loop condition or body. It follows witness bindings
and examines calls inside branches, nested loops and argument expressions.
One qualifying operation suffices, regardless of the trip count.

* Addition, subtraction and multiplication on `A` qualify, including their
  in-place forms. Equality and ordering comparisons also qualify. These
  operations can occur in a loop without indexing.
* Reads and writes qualify when Boxing has a raw accessor for the concrete
  receiver and index expression. For example, a read of `FixedArray[N, A]`
  alone selects only the `float` worker. Matrix access needs an explicit
  pair of indices that Boxing can split.

Setting up a witness, forwarding it to a helper, taking an array's length
or doing arithmetic on an unrelated integer index does not qualify.
Operations before or after a loop, including its `else` suite, count only
if they are themselves inside an enclosing loop.

Only positional parameters with known representations qualify. An element
argument or result can cross the boundary through unboxing or boxing.
Ordinary `int` and `bool` parameters and results stay unboxed, so a search
can return `bool` directly. Other arguments and results must keep their
representation. The pass skips a substitution that changes a parameter to
the unboxed eight-float representation. Length witnesses stay in their
original order, so different dimensions use the same worker.

## Dispatch and fallback

The pass records the canonical builtin witnesses for each worker. Both code
generators use this plan to compare witness pointers at function entry.
`Eq` and `Ord` use the same builtin witness for each element type.
`Minus` has its own witness, reached through the `W_Minus` field of the
`Integral` witness for `int` or the `RealFloat` witness for `float`.
The guard and the worker use the same path to that object.

Only after all checks succeed does the entry point unbox element arguments
and call the worker. A mismatch continues into the original polymorphic
body with the supplied witnesses.

Workers pass through Boxing and [Loop optimisation](loop_opt.md) with
concrete types. Each cloned range iterator has its own identity so the
workers and generic body cannot share a loop plan accidentally. Both C and
Zig backends keep their ordinary bounds checks and floating-point rules.
A failed loop guard selects the checked loop within the worker. This is
independent of the earlier witness check.
