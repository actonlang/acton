// Optional macOS arm64 path. The compiler has checked array lengths,
// strides, independence, positive limits and an explicit fused recurrence.
const std = @import("std");
const P = [*]f64;
const CP = [*]const f64;
extern fn acton_sme_pack_a(m: usize, k: usize, a: CP, pa: P) void;
extern fn acton_sme_slab(pa: CP, b: CP, dst: P, k: usize, n: usize, rows: usize) void;
extern fn acton_sme_thread_ready() c_int;
extern fn sysctlbyname(name: [*:0]const u8, value: *c_int, len: *usize, new: ?*const anyopaque, size: usize) c_int;
extern fn getenv(key: [*:0]const u8) ?[*:0]const u8;
extern fn write(fd: c_int, data: [*]const u8, n: usize) isize;
extern fn malloc(bytes: usize) ?*anyopaque;
extern fn free(buf: ?*anyopaque) void;

const Mode = enum(u8) { unknown, off, use, trace_off, trace_use };
var cached: Mode = .unknown;

fn feature(name: [*:0]const u8) bool {
    var value: c_int = 0;
    var len: usize = @sizeOf(c_int);
    return sysctlbyname(name, &value, &len, null, 0) == 0 and len == @sizeOf(c_int) and value == 1;
}

// Hardware and the diagnostic override are process-wide. The vector
// length and live/lazy ZA state must be checked on the actual worker.
fn mode() Mode {
    const seen = @atomicLoad(Mode, &cached, .acquire);
    if (seen != .unknown) return seen;
    const env = if (getenv("ACTON_SME")) |p| std.mem.span(p) else "";
    const trace = std.mem.eql(u8, env, "trace") or std.mem.eql(u8, env, "trace-off");
    const enabled = !std.mem.eql(u8, env, "off") and !std.mem.eql(u8, env, "trace-off") and
        feature("hw.optional.arm.FEAT_SME2") and feature("hw.optional.arm.FEAT_SME_F64F64");
    const result: Mode = if (enabled) (if (trace) .trace_use else .use) else (if (trace) .trace_off else .off);
    @atomicStore(Mode, &cached, result, .release);
    return result;
}

fn skip(state: Mode, reason: []const u8) bool {
    if (state == .trace_off or state == .trace_use) _ = write(2, reason.ptr, reason.len);
    return false;
}

// The one copy of product in a program, which rt.tryProduct calls
comptime {
    @export(&product, .{ .name = "acton_sme_product" });
}

fn product(rows: i64, depth: i64, cols: i64, a: CP, b: CP, c: P) callconv(.c) bool {
    const state = mode();
    if (state == .off or state == .trace_off) return skip(state, "portable: disabled or unavailable\n");
    if (rows <= 0 or depth <= 0 or cols <= 0) return false;
    const m: usize = @intCast(rows);
    const k: usize = @intCast(depth);
    const n: usize = @intCast(cols);
    // One slab of packed A, rounded to full 16-row panels. No packing of B.
    const capped: usize = @min(m, 512);
    const pitch = ((capped + 15) / 16) * 16;
    if (k > (8 * 1024 * 1024 / @sizeOf(f64)) / pitch) return skip(state, "portable: workspace limit\n");
    if (acton_sme_thread_ready() == 0) return skip(state, "portable: thread state\n");
    const raw = malloc(pitch * k * @sizeOf(f64)) orelse return skip(state, "portable: allocation failed\n");
    defer free(raw);
    const work: P = @ptrCast(@alignCast(raw));
    var base: usize = 0;
    while (base < m) : (base += 512) {
        const height = @min(512, m - base);
        acton_sme_pack_a(height, k, a + base * k, work);
        acton_sme_slab(work, b, c + base * n, k, n, height);
    }
    if (state == .trace_use) _ = write(2, "SME\n", 4);
    return true;
}

// Only these guarded assembly regions enable SME. Keep the labels local
// to the object so multiple Acton libraries can include this module.
// No allocator or runtime calls are made while in streaming mode.
comptime {
    asm (
        \\.text
        \\.arch armv9-a+sme2+sme-f64f64
        \\_acton_sme_thread_ready:
        \\mov w0, #0
        \\mrs x8, SVCR
        \\cbnz x8, 1f
        \\mrs x8, TPIDR2_EL0
        \\cbnz x8, 1f
        \\rdsvl x8, #1
        \\cmp x8, #64
        \\cset w0, eq
        \\1:
        \\ret
    );
}
// One streaming region per left slab. x0 counts rows, x1 is the depth,
// x2 points into row 0 of this group, x3 advances through the output.
// Horizontal loads + vertical stores transpose without FP operations.
comptime {
    asm (
        \\.text
        \\.arch armv9-a+sme2+sme-f64f64
        \\.p2align 5
        \\_acton_sme_pack_a:
        \\cbz x0, 9f
        \\cbz x1, 9f
        \\stp d8, d9, [sp, #-64]!
        \\stp d10, d11, [sp, #16]
        \\stp d12, d13, [sp, #32]
        \\stp d14, d15, [sp, #48]
        \\smstart
        \\ptrue p0.d
        \\lsl x4, x1, #3
        \\mov x9, #8
        \\mov x10, #16
        \\mov x11, #24
        \\1:
        \\mov x5, x1
        \\add x8, x2, x4, lsl #4
        \\cmp x0, #16
        \\b.lt 5f
        \\cmp x5, #32
        \\b.lt 5f
        \\
        \\// Full panel: 16 rows by 32 columns in eight 8 x 8 tiles.
        \\2:
        \\mov x6, x2
        \\add x7, x2, x4, lsl #3
        \\mov x12, #0
        \\3:
        \\ld1d {za0h.d[w12,0]}, p0/z, [x6]
        \\ld1d {za1h.d[w12,0]}, p0/z, [x6,x9,lsl #3]
        \\ld1d {za2h.d[w12,0]}, p0/z, [x6,x10,lsl #3]
        \\ld1d {za3h.d[w12,0]}, p0/z, [x6,x11,lsl #3]
        \\ld1d {za4h.d[w12,0]}, p0/z, [x7]
        \\ld1d {za5h.d[w12,0]}, p0/z, [x7,x9,lsl #3]
        \\ld1d {za6h.d[w12,0]}, p0/z, [x7,x10,lsl #3]
        \\ld1d {za7h.d[w12,0]}, p0/z, [x7,x11,lsl #3]
        \\add x6, x6, x4
        \\add x7, x7, x4
        \\add x12, x12, #1
        \\cmp x12, #8
        \\b.ne 3b
        \\mov x12, #0
        \\add x13, x3, #1024
        \\add x14, x3, #2048
        \\add x15, x3, #3072
        \\4:
        \\st1d {za0v.d[w12,0]}, p0, [x3]
        \\st1d {za4v.d[w12,0]}, p0, [x3,x9,lsl #3]
        \\st1d {za1v.d[w12,0]}, p0, [x13]
        \\st1d {za5v.d[w12,0]}, p0, [x13,x9,lsl #3]
        \\st1d {za2v.d[w12,0]}, p0, [x14]
        \\st1d {za6v.d[w12,0]}, p0, [x14,x9,lsl #3]
        \\st1d {za3v.d[w12,0]}, p0, [x15]
        \\st1d {za7v.d[w12,0]}, p0, [x15,x9,lsl #3]
        \\add x3, x3, #128
        \\add x13, x13, #128
        \\add x14, x14, #128
        \\add x15, x15, #128
        \\add x12, x12, #1
        \\cmp x12, #8
        \\b.ne 4b
        \\mov x3, x15
        \\add x2, x2, #256
        \\sub x5, x5, #32
        \\cmp x5, #32
        \\b.ge 2b
        \\cbz x5, 8f
        \\
        \\// Partial panels: 1..16 rows and up to 8 columns per step.
        \\// Missing rows stay zero. Only valid columns are written.
        \\5:
        \\zero {za}
        \\whilelo p1.d, xzr, x5
        \\mov x6, x2
        \\mov x12, #0
        \\cmp x0, #8
        \\csel x16, x0, x9, lo
        \\6:
        \\ld1d {za0h.d[w12,0]}, p1/z, [x6]
        \\add x6, x6, x4
        \\add x12, x12, #1
        \\cmp x12, x16
        \\b.lo 6b
        \\subs x16, x0, #8
        \\b.le 7f
        \\cmp x16, #8
        \\csel x16, x16, x9, lo
        \\mov x12, #0
        \\6:
        \\ld1d {za1h.d[w12,0]}, p1/z, [x6]
        \\add x6, x6, x4
        \\add x12, x12, #1
        \\cmp x12, x16
        \\b.lo 6b
        \\7:
        \\cmp x5, #8
        \\csel x16, x5, x9, lo
        \\mov x12, #0
        \\6:
        \\st1d {za0v.d[w12,0]}, p0, [x3]
        \\st1d {za1v.d[w12,0]}, p0, [x3,x9,lsl #3]
        \\add x3, x3, #128
        \\add x12, x12, #1
        \\cmp x12, x16
        \\b.lo 6b
        \\add x2, x2, #64
        \\subs x5, x5, x16
        \\b.ne 5b
        \\8:
        \\mov x2, x8
        \\subs x0, x0, #16
        \\b.gt 1b
        \\smstop
        \\ldp d14, d15, [sp, #48]
        \\ldp d12, d13, [sp, #32]
        \\ldp d10, d11, [sp, #16]
        \\ldp d8, d9, [sp], #64
        \\9:
        \\ret
    );
}

fn digit(comptime n: usize) []const u8 {
    return &[_]u8{'0' + n};
}

// The loop shape is decided before k. Row tiles 0..3 hold rows 0..7,
// tiles 4..7 hold rows 8..15. Predicates p5/p6 select valid rows and
// p1..p4 select valid columns in each 8-wide fragment.
fn reduction(comptime rows: usize, comptime cols: usize) []const u8 {
    var s: []const u8 =
        \\mov x1, x8
        \\mov x3, x15
        \\zero {za}
        \\3:
        \\
    ;
    if (rows == 1) {
        s = s ++ "ld1d {z0.d}, p5/z, [x0]\n";
    } else {
        s = s ++ "ld1d {z0.d-z1.d}, pn8/z, [x0]\n";
    }
    if (cols == 1) {
        s = s ++ "ld1d {z4.d}, p1/z, [x1]\n";
    } else {
        s = s ++ "ld1d {z4.d-z7.d}, pn9/z, [x1]\n";
    }
    for (0..rows) |r| {
        for (0..cols) |j| {
            s = s ++ "fmopa za" ++ digit(4 * r + j) ++ ".d, p" ++ digit(5 + r) ++ "/m, p" ++ digit(1 + j) ++ "/m, z" ++ digit(r) ++ ".d, z" ++ digit(4 + j) ++ ".d\n";
        }
    }
    return s ++
        \\add x0, x0, #128
        \\add x1, x1, x6
        \\subs x3, x3, #1
        \\b.ne 3b
        \\
    ;
}

fn stores(comptime row: usize, comptime cols: usize) []const u8 {
    const ptr = if (row == 0) "x13" else "x14";
    var s: []const u8 = "";
    const address = [_][]const u8{ "", ", x9, lsl #3", ", x10, lsl #3", ", x11, lsl #3" };
    for (0..cols) |j| {
        s = s ++ "st1d {za" ++ digit(4 * row + j) ++ "h.d[w12,0]}, p" ++ digit(j + 1) ++ ", [" ++ ptr ++ address[j] ++ "]\n";
    }
    return s;
}

// Entry x5 is the remaining row count. The first store loop handles
// pairs of rows where both exist. A second loop finishes a short tile.
fn stripe(comptime label: []const u8, comptime cols: usize) []const u8 {
    return label ++ digit(cols) ++ ":\n" ++
        \\4:
        \\whilelo p5.d, xzr, x5
        \\whilelo p6.d, x9, x5
        \\cmp x5, #8
        \\b.ls 5f
        \\
    ++ reduction(2, cols) ++
        \\mov x12, #0
        \\mov x13, x2
        \\add x14, x2, x6, lsl #3
        \\sub x1, x5, #8
        \\cmp x1, #8
        \\csel x1, x1, x9, lo
        \\1:
        \\
    ++ stores(0, cols) ++ stores(1, cols) ++
        \\add x13, x13, x6
        \\add x14, x14, x6
        \\add x12, x12, #1
        \\cmp x12, x1
        \\b.ne 1b
        \\cmp x12, #8
        \\b.eq 2f
        \\mov x1, #8
        \\b 6f
        \\2:
        \\add x2, x2, x6, lsl #4
        \\subs x5, x5, #16
        \\b.gt 4b
        \\
    ++ "b " ++ label ++ "next\n" ++
        \\5:
        \\
    ++ reduction(1, cols) ++
        \\mov x1, x5
        \\mov x12, #0
        \\mov x13, x2
        \\6:
        \\
    ++ stores(0, cols) ++
        \\add x13, x13, x6
        \\add x12, x12, #1
        \\cmp x12, x1
        \\b.ne 6b
        \\
    ++ "b " ++ label ++ "next\n";
}

// x17 packed A, x8 B stripe, x4 C stripe, x15 depth, x16 height,
// x6 row stride in bytes, x7 remaining columns. Keep one streaming region
// per slab. The architecture clears vector registers at mode changes.
fn slab(comptime name: []const u8) []const u8 {
    const label = "L" ++ name;
    var s: []const u8 = ".text\n.arch armv9-a+sme2+sme-f64f64\n.p2align 5\n_" ++ name ++ ":\n" ++
        \\stp d8, d9, [sp, #-64]!
        \\stp d10, d11, [sp, #16]
        \\stp d12, d13, [sp, #32]
        \\stp d14, d15, [sp, #48]
        \\smstart
        \\ptrue pn8.d
        \\mov x17, x0
        \\mov x8, x1
        \\mov x15, x3
        \\mov x16, x5
        \\mov x7, x4
        \\lsl x6, x4, #3
        \\mov x4, x2
        \\mov x9, #8
        \\mov x10, #16
        \\mov x11, #24
        \\
    ++ label ++ "start:\n" ++
        \\mov x0, x17
        \\mov x2, x4
        \\mov x5, x16
        \\whilelo pn9.d, xzr, x7, vlx4
        \\whilelo p1.d, xzr, x7
        \\whilelo p2.d, x9, x7
        \\whilelo p3.d, x10, x7
        \\whilelo p4.d, x11, x7
        \\
    ;
    s = s ++ "cmp x7, #8\nb.ls " ++ label ++ "1\ncmp x7, #16\nb.ls " ++ label ++ "2\ncmp x7, #24\nb.ls " ++ label ++ "3\n";
    s = s ++ stripe(label, 4);
    for (1..4) |c| s = s ++ stripe(label, c);
    return s ++ label ++ "next:\n" ++
        \\add x8, x8, #256
        \\add x4, x4, #256
        \\subs x7, x7, #32
        \\
    ++ "b.gt " ++ label ++ "start\n" ++
        \\smstop
        \\ldp d14, d15, [sp, #48]
        \\ldp d12, d13, [sp, #32]
        \\ldp d10, d11, [sp, #16]
        \\ldp d8, d9, [sp], #64
        \\ret
        \\
    ;
}

comptime {
    @setEvalBranchQuota(50000);
    asm (slab("acton_sme_slab"));
}
