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
subtraction and multiplication of same-index loads and unboxed float
parameters or locals bound before the loop. For example, AXPY updates
`y` in place using a scalar coefficient.

```acton
mut def axpy(alpha: float, x: array[float], y: array[float]):
    for i in range(len(y)):
        y[i] = alpha * x[i] + y[i]
```

The C loop uses `alpha` directly. The Zig kernel receives each distinct
coefficient once by value. A coefficient updated in the loop, a shifted
read, an arbitrary call or a second store prevents this transformation.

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
and zero-length reductions. A data-dependent bound, unrecognised call or
unsupported update leaves the nest unchanged.

## Repeated passes over fixed-width rows

For a flat `array[float]`, CodeGen can check the length once before a
series of passes over the rows. For example, each row here holds two
elements and the inner loop visits only later rows.

```acton
mut def accumulate(xs: array[float], n: int):
    size = len(xs)
    for _ in range(n):
        for i in range(0, size, 2):
            for j in range(i + 2, size, 2):
                xs[i + 1] = xs[i + 1] + xs[j + 1]
```

`genVersionedRows` recognises both counted ranges and explicit `while`
loops. Each row counter must start at zero or one row past an active
counter, use the same positive constant stride and stay below the saved
length. Each element offset must lie within its row. If the length is a
multiple of the stride and the index arithmetic fits, the generated code
loads the storage pointer once and indexes it directly in the original
loop order. Otherwise it runs the checked loops, preserving writes before
the first invalid access.

For a single `matrix[float]` parameter, the row loops can use unit steps
and constant column indices, for example `xs[i,1] = xs[i,1] + xs[j,2]`.
The compiler checks every read and write and derives the minimum width
from the largest column index. Before the outer loop it checks that the
saved row count is present and positive, the matrix has enough rows and
columns, and the requested rows fit in the backing array without integer
overflow. Extra rows and columns are allowed. The fast path uses the
actual column count as the row stride and preserves the order of updates.

This path requires the standard matrix class, zero offset and contiguous
row-major layout. Other layouts, subclasses and failed bounds checks
use the original checked accesses. A computed column or a shifted row
index prevents the optimisation.

## Dense float matrices

The same optimisation applies to ordinary two-coordinate indexing on
`matrix[float]`. For example, a fill can use a scalar coefficient and
expressions computed from the two loop counters.

```acton
for i in range(m):
    for j in range(n):
        a[i,j] = scale * float(i-j) * float(i+j)
```

LoopOpt recognises the concrete float accessors selected by Boxing.
For a single store it keeps the original order, checks the destination
once and emits a counted C loop over the backing array. Clang can
vectorise this loop with either backend. A shifted destination, a
changing coefficient or an unrecognised call keeps the checked loop.

A product can use ordinary arithmetic or explicit FMA.

```acton
for i in range(m):
    for j in range(n):
        total = 0.0
        for k in range(depth):
            total = std.math.fma(a[i,k], b[k,j], total)
        out[i,j] = total
```

The compiler checks that the ranges cover the exact matrix dimensions.
Each receiver must be an instance of the standard matrix class, since a
subclass can override indexing. The offset must be zero, the column
stride one and the row stride equal to the column count. Checked integer
arithmetic establishes that the last linear index fits the backing array.

Under these guards the compiler can use the flat-array reduction schedule.
The two inputs may share storage. Output storage must be distinct from
both inputs, including when a reshape creates a different matrix object
over the same array. The existing interchange and size checks still apply.
The Zig backend can dispatch eligible explicit FMA products to SME, with
a portable Zig implementation on other processors. Ordinary multiplication
and addition keep separate rounding.

Empty dimensions, unsuitable views, short backing arrays or failed
separation checks select the original checked matrix operations in source
order. This preserves virtual indexing, the first failing index and any
writes preceding an exception.

## Varying inner bounds

LoopOpt can also hoist checks from certain two-loop nests where the inner
range changes on every row. The range expressions still run in their
original positions. The compiler derives upper bounds for the guards
before the outer loop.

For `i` in `range(n)`, a strict triangle `range(i)` can visit columns
through `n - 2`. An inclusive triangle `range(i + 1)` can reach `n - 1`.
Both guarantee that `i - k` is nonnegative for each visited column `k`.

In a finite convolution, both ends of the inner range can vary.

```acton
m = len(a)
n = len(b)
for i in range(len(out)):
    lo = 0 if i < n else i - n + 1
    hi = i + 1 if i < m else m
    total = 0.0
    for k in range(lo, hi):
        total += a[k] * b[i - k]
    out[i] = total
```

The two conditionals give `max(0, i - n + 1) <= k < min(i + 1, m)`.
It follows that `0 <= k < m` and `0 <= i - k < n`. LoopOpt checks the
corresponding array lengths once and reuses the storage pointers. The
output may be shorter or longer than a full convolution. An empty inner
range still stores the initial sum. This version retains the source
order of loads and stores, so aliasing is safe.

The proof recognises the conditional forms shown above and checks that
the range uses those same endpoints. Both arms of the upper conditional
must provide an integer, even if its inferred type is `?int`. An unknown
optional end, a different clip or a reversed difference such as `k - i`
retains per-access checking. Failed run-time guards use the original
checked loops, preserving partial writes and the first failing index.

## Accumulating a full convolution

For the clipped loop above, let `j = i - k`. When the output covers
exactly `m + n - 1` elements, every pair with `0 <= k < m` and
`0 <= j < n` occurs once, at output index `k + j`. LoopOpt can therefore
generate the equivalent of

```acton
for i in range(len(out)):
    out[i] = 0.0
for k in range(m):
    for j in range(n):
        out[k + j] += a[k] * b[j]
```

For each `k`, the inner loop visits consecutive, independent output
elements. The compiler can vectorise both multiplication and addition.
Each output still receives its terms in increasing `k` order, with
separate rounding for the expression above. Writing the update as
`total = std.math.fma(a[k], b[i - k], total)` instead gives one rounding
per update. In both cases the output itself holds the partial sums.

LoopOpt requires a private sum with a literal float initial value, a
product of the two indexed reads in either order, and a single final
store to `out[i]`. It preserves the initial value and operand order.
After the bounds checks, the generated code checks that the output
storage is separate from both inputs. The inputs may share storage.
It tests the full span with `len(out) - m == n - 1`, which is safe
for positive lengths even when adding them would overflow.

The current heuristic uses this schedule for filters of at least 64
elements. Shorter filters, partial or extended outputs and aliased
outputs keep the original loop order with hoisted checks. A failed
bounds guard still selects the original checked loop.

## Interchanging independent reductions

For three rectangular loops in `i, j, k` order, LoopOpt can recognise a
private float sum per column `j`. The middle loop must initialise the sum
with a literal and the only store must write the finished sum. The inner
loop can add a term at each `k` or use an explicit fused multiply-add.

```acton
total = total + x * y             # Round the product and then the sum.
total = std.math.fma(x, y, total) # Round once for the whole update.
```

These are alternative updates. In both forms, the operands must be
independent of the running sum. They can use local float temporaries,
such as a difference being squared. For FMA the sum must be the third
argument. For example, `total = std.math.fma(total, y, total)` stays
in the original loop order.

Boxing resolves imported aliases of `std.math.fma` while names are in
scope. A local function named `fma` has no special meaning. LoopOpt
checks the accesses in all three arguments and keeps the two factors
separate until the fused update. The C backend uses the inline math
wrapper for that update, including on the checked fallback.

LoopOpt follows the coefficient of `j` through each affine index, including
saved offsets and running indices. Unit stride in the output proves that
different columns of a row have distinct destinations. The output must
also be disjoint from every input. Builtin arrays own their allocations,
so comparing their storage pointers is sufficient, including for matrix
views sharing a backing array. Inputs may alias each other.

Once these conditions hold, the output row can hold the partial sums.
For example, the new schedule for a row-major matrix product is equivalent
to the following code.

```acton
for i in range(nr):
    for j in range(nc):
        output[i * nc + j] = 0.0
    for k in range(nk):
        for j in range(nc):
            output[i * nc + j] += a[i * nk + k] * b[k * nc + j]
```

Each column still accumulates terms in increasing `k` order. Independent
columns can now be vectorised together. Running indices are reconstructed
from the initial offset and `k` times the stride.

For performance, this version requires at least 16 columns and two terms
per sum. Each input must be invariant or consecutive as `j` varies.
For squared distances, `b[k * nc + j]` qualifies, while `b[j * nk + k]`
is strided for a nontrivial reduction. The compiler tests dynamic strides
at run time. When the bounds fit but the alias or performance conditions
fail, execution uses the hoisted loop in its original order.

## Transposing a reused input

When both sets of points are stored row by row, squared distances read
the second input with a large stride as `j` varies.

```acton
for i in range(nr):
    for j in range(nc):
        total = 0.0
        for k in range(nk):
            diff = a[i * nk + k] - b[j * nk + k]
            total += diff * diff
        output[i * nc + j] = total
```

If direct interchange is unavailable, the default C backend can copy one read-only
input into a temporary with `tmp[k * nc + j] = b[j * nk + k]` before the
outer loop. All `nr` rows reuse that copy. The interchanged loop reads
consecutive columns and preserves the order of terms in each sum.

Every read of that input must use the same dense, zero-offset layout.
Saved row offsets are allowed. Padding, mixed subscripts and multiple
inputs needing a transpose are excluded. The other accesses must pass
the usual interchange checks, including disjoint output storage.

To amortise the copy, the current heuristic requires at least 16 rows,
64 columns and 64 terms per sum. The temporary is limited to 8 MiB.
After the bounds and alias checks, the generated code checks the size
by division before multiplying and requests one pointer-free buffer
from the runtime. If the size test fails or the allocator returns null,
it uses the original-order hoisted loop. A failed bounds check still
runs the original checked loop from the beginning.

## Experimental Zig backend

Application loops use C by default. To try the experimental Zig backend,
build the same Acton project with the following command.

```sh
acton build --fast --loop-backend=zig
```

The option also works with file compilation and `acton run`. Use
`--loop-backend=c` or omit the option to return to C. Switching backends
regenerates implementation files without changing the public interface.

The distribution build selects `--loop-backend=zig` when generating the
standard library. Its builder recursively collects the generated
`*.loops.zig` files under `std/out/types` and makes `acton_reduce` available
to each one. The application build compiles those kernels for its target.
Changing the application's loop backend leaves the installed library
sources unchanged. The generated C still handles failed guards and loops
that do not qualify for Zig.

Both backends use the same LoopOpt analysis. For eligible pointwise
expressions, interchanged reductions (including matrix products and
squared distances), and full convolutions, `Acton.ZigGen` emits scalar
Zig with strict floating-point arithmetic. The Zig compiler can vectorise
independent iterations. Each sum keeps its original accumulation order.

For a dense output indexed by `i * cols + j`, an interchanged reduction
can use `reduceRows` in `base/builtin/reduce.zig`. ZigGen emits a function
that takes the current sum and returns the next sum. For example, it
returns `acc + x * y` for ordinary arithmetic and `@mulAdd(f64, x, y, acc)`
for explicit FMA. Zig specialises the traversal at compile time for the
element type, literal seed and update function. The dimensions, input
pointers and strides remain runtime parameters. Only the output must be
disjoint from the inputs.

`reduceRows` keeps partial sums for 16 independent columns in a Zig
vector, starting each lane at the seed. Each lane accumulates in increasing
`k` order, with the rounding specified by the update function. The loop
writes each block once per pass. If 8 to 15 columns remain, it processes
one more block of 8. A scalar loop handles the last 0 to 7 columns without
evaluating any out-of-range terms. These block sizes are internal to the
Zig helper and can span several hardware registers.

For at least 32 output rows, 128 terms per sum and 128 output columns,
the helper divides the output into tiles of up to 32 rows by 64 columns.
It processes 64 terms per pass, allowing successive rows to reuse the
same input panel. The first pass starts at the seed. Each later pass
loads the previous sum from the output and continues in order. Adding
independent partial sums would change floating-point rounding.

Smaller problems use one pass over the full reduction with the same
register blocking. The thresholds are a performance heuristic.

When LoopOpt proves that every read of one input is at
`j * depth + k`, a dense reduction such as squared distances can use
`reducePanels`. Generated C checks that `depth <= 16384` before allocating
one buffer of `64 * depth` doubles, at most 8 MiB. Zig transposes up to 64
columns at a time into that buffer and uses them for every output row
before reusing the buffer. This works even when a full transpose would
exceed the limit. The last panel may be short. Only the transposed input
uses panel-local indices. Other inputs retain the original column index,
and the output stride and cache-blocking decision use the full width.

Other supported schedules, including padded outputs and full convolutions,
still use loops emitted directly by ZigGen. Those schedules and the default
C backend retain the full transpose where required, with the same 8 MiB cap.

Generated C checks bounds, strides and aliasing before calling Zig once for
the operation. Unsupported schedules retain the C implementation. If the
workspace would exceed the limit or allocation fails, the original-order
loop runs on the input buffers. Failed bounds checks select the checked
loop from the start, preserving writes preceding an error.

A module that calls Zig kernels gets a sibling `*.loops.zig` file next to
its generated C. The builder imports the selected modules' kernels under
one Zig root per library. The C file records whether a companion is needed
so an incremental build can regenerate a missing file and remove one that
has become obsolete.

### Dot products and matrix-vector multiplication

LoopOpt recognises two more reductions over `array[float]`. A dot product
can start with any unboxed floating-point sum.

```acton
for k in range(len(a)):
    total += a[k] * x[k]
```

With at least eight elements and a sufficiently long `x`, the Zig backend
passes the incoming sum to `orderedDot`. This is a plain scalar loop in
Zig. Its products can be computed in parallel while the additions stay in
source order. Short inputs use the original checked C loop.

For a dense row-major matrix, the following loop has independent sums
provided that the output buffer is separate from both inputs.

```acton
for i in range(m):
    total = 0.0
    for k in range(n):
        total += a[i*n+k] * x[k]
    y[i] = total
```

`orderedRows` processes eight rows together using four pairs of doubles.
Each SIMD lane accumulates one row from left to right. A final odd column
updates all eight sums, and any remaining rows use `orderedDot`. Both
kernels use separate multiplication and addition for ordinary arithmetic.
An explicit `std.math.fma` update selects `@mulAdd` at compile time.

With fewer than eight rows, fewer than two columns or overlapping output
and input storage, the original row order runs in C. Failed bounds or
overflow guards select checked C so that earlier rows are written before
any indexing error is raised.

### Dense products on Apple silicon

With `--loop-backend=zig`, a row-major matrix product can use Arm's
Scalable Matrix Extension (SME) on supported macOS arm64 machines.
The source requests single rounding explicitly.

```acton
for i in range(m):
    for j in range(n):
        total = 0.0
        for k in range(depth):
            total = std.math.fma(a[i*depth+k], b[k*n+j], total)
        out[i*n+j] = total
```

LoopOpt recognises two direct array reads with zero base offsets after
interchange. The accumulator must start at positive zero. The same
analysis accepts running indices when their initial values and increments
give the same addresses. ZigGen checks any dynamic strides against
`(depth, 1)` for the left input and `(n, 1)` for the right. The existing
bounds, storage, and minimum size checks still apply, including at least
16 columns and two terms per sum. Ordinary multiply-add expressions,
squared distances and transposed panels keep their existing schedules.

The generated kernel tries `tryProduct` before `reduceRows`. On other
targets the compiler removes that branch. On macOS arm64,
`base/builtin/sme.zig` checks for SME2 and FP64 outer products before
executing any SME instructions. The calling thread must have a 64-byte
streaming vector length and no active streaming mode or live or pending
matrix state. A call that cannot use SME returns before touching the
output, so the portable Zig update can run with the original inputs.
The same fallback applies if the workspace would exceed 8 MiB or its
allocation fails. Failed bounds checks still use the original checked
Acton accesses.

The kernel packs up to 512 rows of the left input at a time, rounding
the row count up to a multiple of 16 for storage. It reads the right
input directly. Each 16 × 32 output tile accumulates FP64 outer products
in increasing `k` order, with one fused update per element per step.
Predicates mask the final rows and columns. The packing and multiplication
routines each leave streaming mode before returning to Zig.

Set `ACTON_SME=off` before launch to run the portable implementation in
the same executable. On macOS arm64, `ACTON_SME=trace` reports the
dispatch decision on standard error for each attempted product.
`ACTON_SME=trace-off` traces while forcing portable execution.
Hardware features and the environment setting are cached on first use.
The thread state and workspace checks run for each eligible call.
