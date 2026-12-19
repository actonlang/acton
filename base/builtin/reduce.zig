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
        var col: i64 = 0;
        while (col < cols) : (col += 1) {
            dst[@intCast(i * cols + col)] = seed;
        }
        var k: i64 = 0;
        while (k < depth) : (k += 1) {
            var j: i64 = 0;
            while (j < cols) : (j += 1) {
                const index: usize = @intCast(i * cols + j);
                const contribution = term(ctx, i, k, j);
                dst[index] = dst[index] + contribution;
            }
        }
    }
}
