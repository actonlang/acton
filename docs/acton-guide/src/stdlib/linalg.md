# std.linalg

Use `matrix[A]` from the `matrix` module when the dimensions are known at
runtime. Use `SizedMatrix[R, C, A]` from `std.linalg` when you also want
the compiler to check dimensions. Both use the same mutable storage.
The element type can be `int` or `float`.

## Multiplying matrices

```python
import std.linalg as la

actor main(env):
    action def __startup__():
        a: la.SizedMatrix[2, 3, int] = la.filled(2)
        b: la.SizedMatrix[3, 4, int] = la.filled(5)
        c = la.sized_product(a, b)
        print(c.shape())
        print(c[0, 0])
        env.exit(0)
```

The result has type `SizedMatrix[2, 4, int]` and each entry is 30. The
signature of `sized_product` uses the same length variable for the number
of columns of the left operand and the number of rows of the right operand.
Changing the type of `b` to `SizedMatrix[5, 4, int]` gives a compile-time
length mismatch.

For dimensions obtained at runtime, call `la.product(a, b)` on ordinary
matrices. Incompatible dimensions raise `ValueError`. Both functions use
the same product loop and allocate a fresh result. With zero terms to
sum, each output entry is zero.

## Accumulation and rounding

`product`, `sized_product` and `dot_view` require `ArrayElement`, `Plus`
and `std.linalg.MulAdd`. Each sum starts at `Plus.__zero__()` and visits
the inner dimension in increasing index order. The library protocol
`MulAdd` defines one step, `mul_add(x, y, acc)`.

* For `int` the step is `acc + x * y`.
* For `float` the step is `std.math.fma(x, y, acc)`, with a single rounding.
  This can retain a small residual after cancellation. An explicit Acton
  expression `acc + x * y` still
  [rounds twice](../primitives/float.md#rounding-a-multiply-and-add).

These rules also apply to polymorphic calls and strided views. Call
`dot_view` on a row and a column to reproduce the corresponding entry
of the matrix product.

Acton [generates Zig by default](../compilation.md#zig-code-generation).
For dense `float` matrices, `product` and `sized_product` share the same
optimised implementation. On supported Macs, it automatically uses Arm's
Scalable Matrix Extension (SME) for eligible products. A portable kernel
handles these products when SME is unavailable. Use `--c-codegen` to
select the C backend instead.

## Constructing a sized matrix

The expected type supplies the dimensions. For example, inside a function
that imports `std.linalg as la` you can write

```python
a: la.SizedMatrix[2, 3, float] = la.zeros()
b: la.SizedMatrix[3, 3, float] = la.identity()
c = la.sized_product(a, b)
```

- `zeros()` and `filled(value)` allocate new matrices.
- `identity()` constructs a square matrix of floats.
- `from_rows(rows)` copies a list of `FixedArray[N, A]` values into a
  fresh `matrix[A]`. The list supplies the number of rows. The common
  length `N` supplies the number of columns even when the list is empty.
- `SizedMatrix(m)` checks an ordinary matrix against the expected
  dimensions and raises `ValueError` on a mismatch. `as_matrix()` returns
  the underlying matrix. Both operations share the elements.

## Shared views

A transpose, row or column shares the original elements. For example,
after constructing `a` above, the following assignment also changes
`a[1, 0]` and `a.transpose()[0, 1]`.

```python
r = a.row(1)
r[0] = 7.0
```

For `a` of type `SizedMatrix[R, C, A]`, the following operations preserve
the dimensions the compiler can determine.

| Expression | Result |
| --- | --- |
| `a.shape()` | The pair of row and column counts |
| `a.strides()` | The pair of row and column strides in elements |
| `a.transpose()` | `SizedMatrix[C, R, A]` |
| `a.row(i)` | `SizedVectorView[C, A]` |
| `a.column(j)` | `SizedVectorView[R, A]` |
| `a.view(r0, r1, c0, c1)` | A `matrix[A]` with half-open row and column bounds |
| `a.reshape(rows, columns)` | A `matrix[A]` sharing contiguous row-major storage |

Reshaping requires the same element count. Invalid view bounds and invalid
reshapes raise `ValueError`. Individual indices are checked at runtime.
Negative and out-of-range indices raise `IndexError`.

A `SizedVectorView` supports indexing, assignment, `size()`, `stride()`
and `as_vector_view()`. Wrapping an ordinary `vector_view` checks its
length. Use `la.dot_view(a.row(i), b.column(j))` to compute a single entry
of a product without copying either vector. The compiler checks that the
two lengths agree.
