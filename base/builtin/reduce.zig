// The loops over arrays of floats that generated Zig runs in an order of its
// own (rt.zig), for the plans of LoopOpt in the compiler.
//
// Called only after LoopOpt's checks of the ranges, sizes and storage.
//
// terms.step(i, k, j, sum) returns sum with term k of the sum for row i and
// column j added to it. It receives the running sum so explicit FMA has just
// one rounding. Each column advances in k order, independently of its peers.
// Inputs may overlap one another.
pub fn reduceRows(
    comptime T: type,
    comptime seed: T,
    rows: i64,
    depth: i64,
    cols: i64,
    noalias dst: [*]T,
    terms: anytype,
) void {
    reduceRegion(T, seed, rows, depth, cols, cols, dst, terms);
}

// The columns that reducePanels copies at a time
pub const panel_columns = 64;

// Every read of src has index j * depth + k. Those elements are copied, some
// columns at a time, to work, which has room for depth * panel_columns, and
// terms.step gets the one that it needs as its last argument.
pub fn reducePanels(
    comptime T: type,
    comptime seed: T,
    rows: i64,
    depth: i64,
    cols: i64,
    noalias dst: [*]T,
    terms: anytype,
    src: [*]const T,
    noalias work: [*]T,
) void {
    const Panel = struct {
        terms: @TypeOf(terms),
        data: [*]const T,
        first: i64,

        pub inline fn step(p: @This(), i: i64, k: i64, j: i64, acc: T) T {
            return p.terms.step(i, k, p.first + j, acc, p.data[@intCast(k * panel_columns + j)]);
        }
    };
    var c: i64 = 0;
    while (c < cols) {
        const count = @min(panel_columns, cols - c);
        var k: i64 = 0;
        while (k < depth) : (k += 1) {
            var j: i64 = 0;
            while (j < count) : (j += 1) {
                work[@intCast(k * panel_columns + j)] = src[@intCast((c + j) * depth + k)];
            }
        }
        // Shifting the output base keeps both addresses panel-local.
        // Only the operation sees the original column index.
        const output = dst + @as(usize, @intCast(c));
        reduceRegion(T, seed, rows, depth, count, cols, output, Panel{ .terms = terms, .data = work, .first = c });
        c += count;
    }
}

// cols is the width of this region. The output stride is the full width
// of the problem, which determines whether to use cache blocks.
inline fn reduceRegion(
    comptime T: type,
    comptime seed: T,
    rows: i64,
    depth: i64,
    cols: i64,
    stride: i64,
    noalias dst: [*]T,
    terms: anytype,
) void {
    const use_cache_blocks = rows >= 32 and depth >= 128 and stride >= 128;
    if (!use_cache_blocks) {
        reduceTile(T, seed, .{ .end = rows }, .{ .end = depth }, .{ .end = cols }, stride, dst, terms);
        return;
    }

    // Reuse a 64 by 64 input panel across up to 32 output rows.
    var ii: i64 = 0;
    while (ii < rows) {
        const row = tile(ii, rows, 32);
        var jj: i64 = 0;
        while (jj < cols) {
            const col = tile(jj, cols, 64);
            var kk: i64 = 0;
            while (kk < depth) {
                const span = tile(kk, depth, 64);
                reduceTile(T, seed, row, span, col, stride, dst, terms);
                kk = span.end;
            }
            jj = col.end;
        }
        ii = row.end;
    }
}

const Range = struct {
    start: i64 = 0,
    end: i64,
};

fn tile(start: i64, limit: i64, size: i64) Range {
    return .{ .start = start, .end = start + @min(size, limit - start) };
}

// Each pass continues the previous sum. Adding independently reduced
// panels would change rounding. Only the first pass uses the seed.
inline fn reduceTile(
    comptime T: type,
    comptime seed: T,
    row: Range,
    span: Range,
    col: Range,
    stride: i64,
    noalias dst: [*]T,
    terms: anytype,
) void {
    @setFloatMode(.strict);
    var i = row.start;
    while (i < row.end) : (i += 1) {
        var j = col.start;
        // Keep independent sums in registers until the end of this pass.
        // After the full blocks, at most one block of eight fits.
        inline for (.{ 16, 8 }) |width| {
            const V = @Vector(width, T);
            while (col.end - j >= width) : (j += width) {
                const base: usize = @intCast(i * stride + j);
                var sums: V = if (span.start == 0) @splat(seed) else dst[base..][0..width].*;
                var k = span.start;
                while (k < span.end) : (k += 1) {
                    inline for (0..width) |lane| {
                        sums[lane] = terms.step(i, k, j + lane, sums[lane]);
                    }
                }
                dst[base..][0..width].* = sums;
            }
        }
        // Evaluate only the remaining columns, without reading past a row.
        while (j < col.end) : (j += 1) {
            const base: usize = @intCast(i * stride + j);
            var sum: T = if (span.start == 0) seed else dst[base];
            var k = span.start;
            while (k < span.end) : (k += 1) {
                sum = terms.step(i, k, j, sum);
            }
            dst[base] = sum;
        }
    }
}

inline fn addProduct(comptime fused: bool, a: anytype, x: @TypeOf(a), s: @TypeOf(a)) @TypeOf(a) {
    @setFloatMode(.strict);
    return if (fused) @mulAdd(@TypeOf(a), a, x, s) else s + a * x;
}

// Keep a single ordered accumulator. LLVM may vectorize independent
// products, but splitting the sum into partial sums would change rounding.
pub fn orderedDot(
    comptime fused: bool,
    n: usize,
    a: [*]const f64,
    x: [*]const f64,
    seed: f64,
) f64 {
    @setFloatMode(.strict);
    var total = seed;
    var k: usize = 0;
    while (k < n) : (k += 1) total = addProduct(fused, a[k], x[k], total);
    return total;
}

// Four pairs of rows share the input vector. Each lane accumulates one
// complete dot product in source order. The caller checked the extents
// and ruled out overlap between y and either input.
pub fn orderedRows(
    comptime fused: bool,
    m: usize,
    n: usize,
    a: [*]const f64,
    x: [*]const f64,
    noalias y: [*]f64,
) void {
    @setFloatMode(.strict);
    var i: usize = 0;
    const V = @Vector(2, f64);
    const pairs = 4;
    while (m - i >= 2 * pairs) : (i += 2 * pairs) {
        var sums: [pairs]V = @splat(@splat(0));
        var k: usize = 0;
        while (n - k >= 2) : (k += 2) {
            const b0: V = @splat(x[k]);
            const b1: V = @splat(x[k + 1]);
            inline for (0..pairs) |q| {
                const base = (i + 2 * q) * n + k;
                const u: V = a[base..][0..2].*;
                const v: V = a[base + n ..][0..2].*;
                // Transpose a 2 by 2 block in registers.
                const left = @shuffle(f64, u, v, @Vector(2, i32){ 0, -1 });
                const right = @shuffle(f64, u, v, @Vector(2, i32){ 1, -2 });
                sums[q] = addProduct(fused, left, b0, sums[q]);
                sums[q] = addProduct(fused, right, b1, sums[q]);
            }
        }
        if (k < n) {
            inline for (0..pairs) |q| {
                const off = (i + 2 * q) * n + k;
                sums[q] = addProduct(fused, V{ a[off], a[off + n] }, @splat(x[k]), sums[q]);
            }
        }
        inline for (0..pairs) |q| y[i + 2 * q ..][0..2].* = sums[q];
    }
    while (i < m) : (i += 1) y[i] = orderedDot(fused, n, a + i * n, x, 0.0);
}
