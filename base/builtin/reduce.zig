// Called only after LoopOpt's checks of the ranges, sizes and storage.
// Each output sees the contributions in order of increasing k. Independent
// columns form the innermost loop. Inputs may overlap one another.
pub inline fn reduceRows(
    comptime T: type,
    comptime seed: T,
    comptime term: anytype,
    rows: i64,
    depth: i64,
    cols: i64,
    noalias dst: [*]T,
    ctx: anytype,
) void {
    const use_cache_blocks = rows >= 32 and depth >= 128 and cols >= 128;
    if (!use_cache_blocks) {
        reduceTile(T, seed, term, .{ .end = rows }, .{ .end = depth }, .{ .end = cols }, cols, dst, ctx);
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
                const terms = tile(kk, depth, 64);
                reduceTile(T, seed, term, row, terms, col, cols, dst, ctx);
                kk = terms.end;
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
    comptime term: anytype,
    row: Range,
    terms: Range,
    col: Range,
    stride: i64,
    noalias dst: [*]T,
    ctx: anytype,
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
                var sums: V = if (terms.start == 0) @splat(seed) else dst[base..][0..width].*;
                var k = terms.start;
                while (k < terms.end) : (k += 1) {
                    var contribution: V = undefined;
                    inline for (0..width) |lane| {
                        contribution[lane] = term(ctx, i, k, j + lane);
                    }
                    sums += contribution;
                }
                dst[base..][0..width].* = sums;
            }
        }
        // Evaluate only the remaining columns, without reading past a row.
        while (j < col.end) : (j += 1) {
            const base: usize = @intCast(i * stride + j);
            var sum: T = if (terms.start == 0) seed else dst[base];
            var k = terms.start;
            while (k < terms.end) : (k += 1) {
                sum += term(ctx, i, k, j);
            }
            dst[base] = sum;
        }
    }
}
