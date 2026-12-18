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
