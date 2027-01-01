# Numeric specialisation

[Lambda lifting](lambda_lift.md) leaves polymorphic functions with explicit
witness parameters. Before [Boxing](boxing.md), `Acton.Specialise` can
make private copies of a function for concrete element types. For example,

```acton
def dot[A(ArrayElement, Times[A])](a: array[A], b: array[A]) -> A:
    s: A = Plus.__zero__()
    for i in range(len(a)):
        s = s + a[i] * b[i]
    return s
```

The defining module keeps the original function and its calling convention.
It also compiles a worker for `int` and one for `float`. A caller in another
module supplies the usual witnesses, even when it is itself polymorphic.
For `dot`, the public C and Zig headers declare only the generic entry point.
The Zig generator emits private functions in the same `.zig` module as
`dot`. With `--c-codegen`, the C generator makes the workers `static`.

## Selection

The pass considers top-level pure and mutating functions with one element
type variable `A` of kind Type and any number of length variables. At least
one protocol witness must have `A` as its receiver. The supported builtin
constraints are `ArrayElement`, `Eq`, `Ord`, `Plus`, `Times[A]`, `Minus`,
`Div[float]` and `Div[A]`. An unsupported constraint such as `Show` leaves
the function generic.

For example, the `Plus` witness alone lets the compiler select a worker for
this sum, even when the caller is in another module.

```acton
def list_sum[A(Plus)](xs: list[A]) -> A:
    total: A = Plus.__zero__()
    for x in xs:
        total = total + x
    return total
```

The numeric workers unbox each element and keep the running total unboxed.
The list keeps its usual boxed storage. A call with a list of strings uses
the original polymorphic loop. The same selection rule applies to arithmetic
on scalar parameters in a loop.

Conversely, copying array elements needs no arithmetic on `A`.

```acton
mut def copy_all[A(ArrayElement)](dst: array[A], src: array[A]):
    for i in range(len(src)):
        dst[i] = src[i]
```

The `Collection` extension for `array[A]` requires only `ArrayElement`.
It provides `len`, iteration and construction from an iterable. The
`Container` extension adds membership tests (`in` and `not in`), which
also require `Eq` to compare elements.

For each of `int` and `float`, the pass looks for an operation on `A` that
Boxing can unbox in a loop condition or body. It follows witness bindings
and examines calls inside branches, nested loops and argument expressions.
One qualifying operation suffices, regardless of the trip count.

* Addition, subtraction, multiplication and true division on `A` qualify,
  including their in-place forms. Equality and ordering comparisons also
  qualify. These operations can occur in a loop without indexing.
* Reads and writes qualify when Boxing has a raw accessor for the concrete
  receiver and index expression. For example, a read of `FixedArray[N, A]`
  alone selects only the `float` worker. Matrix access needs an explicit
  pair of indices that Boxing can split.
* A call to an eligible scalar method of a local protocol also qualifies.
  The pass checks a concrete extension defined in the same module. It
  accepts a single pure method whose entire computation is a call to
  `std.math.fma(x, y, acc)` or the arithmetic `acc + x * y`. The first
  two arguments occur once, in order, and the accumulator must be
  a variable. This covers the two extensions of `std.linalg.MulAdd`.
  The method body determines the rounding rule independently of the
  protocol and method names. If a call cannot be expanded or the witness
  is forwarded, the compiler skips that worker.

Setting up a witness, forwarding it to a helper, taking an array's length
or doing arithmetic on an unrelated integer index does not qualify.
Operations before or after a loop, including its `else` suite, count only
if they are themselves inside an enclosing loop.

Only positional parameters with known representations qualify. An element
argument or result can cross the boundary through unboxing or boxing.
Ordinary `int`, `float` and `bool` parameters and results stay unboxed,
so a search can return `bool` directly. Other arguments and results keep their
representation. The pass skips a substitution that changes a parameter to
the unboxed eight-float representation. Length witnesses stay in their
original order, so different dimensions use the same worker.

## Division and result types

The compiler substitutes the candidate element type into each constraint
before matching it against the available builtin witnesses. The parameter
of `Div` specifies the result of `/`. Both operands have the receiver type.

```acton
def sum_ratios[A(ArrayElement, Div[float])](a: array[A], b: array[A], n: int) -> float:
    total = 0.0
    for i in range(n):
        total = total + a[i] / b[i]
    return total
```

Both `int` and `float` implement `Div[float]`. In both workers the quotient,
accumulator and return value are `float`. A function requiring `Div[A]`
instead gets only a `float` worker, since `int` lacks `Div[int]`. This check
applies even when indexing alone makes the loop worth specialising.

For integer operands the generated code calls `int_DIV` in C or
`rt.div(B.int, ...)` in Zig. Both check for zero before converting the
operands to double precision and dividing. A zero
raises `ZeroDivisionError` at the original operation, preserving earlier
writes. For floating-point operands ordinary division retains signed
infinities and NaNs. QuickType preserves the floating result of raw integer
true division when the quotient occurs in a comparison or another call.

## Dispatch and fallback

The pass records the canonical builtin witnesses for each worker. Both code
generators use this plan to compare witness pointers at function entry.
`Eq` and `Ord` use the same builtin witness for each element type.
`Minus` has its own witness, reached through the `W_Minus` field of the
`Integral` witness for `int` or the `RealFloat` witness for `float`.
The guard and the worker use the same path to that object.

A library extension can have multiple witness objects. For these the
guard compares the method table with the exact class whose method was
expanded. A different implementation receives the original calls even
when all builtin witnesses match.

Only after all checks succeed does the entry point unbox element arguments
and call the worker. A mismatch continues into the original polymorphic
body with the supplied witnesses.

Workers pass through Boxing and [Loop optimisation](loop_opt.md) with
concrete types. Each cloned range iterator has its own identity so the
workers and generic body cannot share a loop plan accidentally. Both C and
Zig backends keep their ordinary bounds checks and floating-point rules.
A failed loop guard selects the checked loop within the worker. This is
independent of the earlier witness check.
