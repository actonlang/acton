# Loop optimisation

After [Boxing](boxing.md), `Acton.LoopOpt` searches the boxed module for
pointwise loops over `array[float]` parameters. For example, consider

```acton
mut def combine(a: array[float], b: array[float], c: array[float], dst: array[float]):
    for i in range(len(dst)):
        dst[i] = a[i] * b[i] + c[i]
```

The pass records the destination, the distinct inputs and the arithmetic
expression under the iterator name allocated by the normalizer. The original
loop remains available for checked execution. The expression can use addition,
subtraction and multiplication of same-index loads. A shifted read, an
arbitrary call or a second store prevents this transformation.

[Codegen](codegen.md) confirms the counted range visits every destination
index from zero in steps of one. If each input is at least as long as the
destination, it loads each storage pointer once and emits a scalar loop with
direct element accesses. The C compiler can vectorize this loop. Each array
can also serve as the destination, so the generated pointers can alias.

For a short input the checked loop starts at zero. If the first invalid index
is 3, the first three results are already stored when the loop raises
`IndexError`. Raising the error at the length check would lose those writes.

## Nested loops

For rectangular nests of two or more counted loops, LoopOpt also accepts
float arrays bound to local names before entering the nest. Each loop has a
zero start, unit step, and an invariant limit. A supported index is a sum
of nonnegative offsets and loop indices scaled by invariant strides. For
example, consider the inner loop of a matrix product.

```acton
left = i * row_stride
right = j * column_stride
total = 0.0
for k in range(nk):
    total += a[left] * b[right]
    left += ls
    right += rs
output[i * nc + j] = total
```

If `i` runs over `range(nr)` and `j` over `range(nc)`, the largest index
read from `a` is `(nr - 1) * row_stride + (nk - 1) * ls`. The update
after the last read must also fit in an integer. LoopOpt recognises such
induction variables when the parent initialises them, the inner loop
increments them once at the end of each iteration, and their final values
are unused. A direct subscript such as `a[i * nk + k]` uses the same
bounds analysis.

Codegen checks the bounds with overflow-detecting arithmetic before the
outer loop. Empty dimensions, negative strides, overflow or insufficient
storage select the original checked nest. This preserves partial writes
and zero-length reductions. Both paths use the same loop and arithmetic
emitters and visit elements in the original order, including when inputs
and outputs alias. A data-dependent bound, unrecognised call or unsupported
update leaves the nest unchanged.
