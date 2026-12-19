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
    @setFloatMode(.strict);
    var i: i64 = 0;
    while (i < rows) : (i += 1) {
        var j: i64 = 0;
        // Keep independent sums in registers across the entire reduction.
        // After the full blocks, at most one block of eight fits.
        inline for (.{ 16, 8 }) |width| {
            const V = @Vector(width, T);
            while (cols - j >= width) : (j += width) {
                var sums: V = @splat(seed);
                var k: i64 = 0;
                while (k < depth) : (k += 1) {
                    var contribution: V = undefined;
                    inline for (0..width) |lane| {
                        contribution[lane] = term(ctx, i, k, j + lane);
                    }
                    sums += contribution;
                }
                const base: usize = @intCast(i * cols + j);
                dst[base..][0..width].* = sums;
            }
        }
        // Evaluate only the remaining columns, without reading past a row.
        while (j < cols) : (j += 1) {
            var sum: T = seed;
            var k: i64 = 0;
            while (k < depth) : (k += 1) {
                sum += term(ctx, i, k, j);
            }
            dst[@intCast(i * cols + j)] = sum;
        }
    }
}
