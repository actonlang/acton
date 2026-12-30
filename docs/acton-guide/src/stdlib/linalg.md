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
- `SizedMatrix(m)` checks an ordinary matrix against the expected
  dimensions and raises `ValueError` on a mismatch. `as_matrix()` returns
  the underlying matrix. Both operations share the elements.

## Shared views

A transpose shares the original elements. After constructing `a` above,
assigning to `a[1, 0]` also changes `a.transpose()[0, 1]`.

For `a` of type `SizedMatrix[R, C, A]`, the following operations preserve
the dimensions the compiler can determine.

| Expression | Result |
| --- | --- |
| `a.shape()` | The pair of row and column counts |
| `a.strides()` | The pair of row and column strides in elements |
| `a.transpose()` | `SizedMatrix[C, R, A]` |
| `a.view(r0, r1, c0, c1)` | A `matrix[A]` with half-open row and column bounds |
| `a.reshape(rows, columns)` | A `matrix[A]` sharing contiguous row-major storage |

Reshaping requires the same element count. Invalid view bounds and invalid
reshapes raise `ValueError`. Individual indices are checked at runtime.
Negative and out-of-range indices raise `IndexError`.
