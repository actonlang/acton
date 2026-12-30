# std.linalg

Use `matrix[A]` from the `matrix` module when the dimensions are known at
runtime. Use `SizedMatrix[R, C, A]` from `std.linalg` when you also want
the compiler to check dimensions. Both use the same mutable storage.
The element type can be `int` or `float`.

## Constructing a sized matrix

The expected type supplies the dimensions. For example, inside a function
that imports `std.linalg as la` you can write

```python
a: la.SizedMatrix[2, 3, float] = la.zeros()
b: la.SizedMatrix[3, 3, float] = la.identity()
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
