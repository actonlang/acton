// The write barrier of wbar.h for Zig code, for the stores of single pointers.
// The rule there says which stores need it.

// The block size and the number of dirty bits that wbar.h reads from
// acton_gc_config.h
const config = @import("acton_gc_config");

const Bits = [*]volatile usize;

// What this file uses of C
pub const c = struct {
    pub extern var acton_gc_dirty_bits: ?Bits;
};

// Whether the collector reads the dirty bits, which it does in incremental
// mode only
inline fn incremental() bool {
    if (c.acton_gc_dirty_bits != null) {
        @branchHint(if (config.generational) .likely else .unlikely);
        return true;
    }
    return false;
}

inline fn dirty(bits: Bits, addr: usize) void {
    const i = (addr >> config.log_block) & ((@as(usize, 1) << config.log_pht) - 1);
    const mask = @as(usize, 1) << @intCast(i % @bitSizeOf(usize));
    const word = &bits[i / @bitSizeOf(usize)];
    if (word.* & mask == 0) {
        @branchHint(.unlikely);
        _ = @atomicRmw(usize, @volatileCast(word), .Or, mask, .monotonic);
    }
}

// slot.* = v with the barrier, for a slot in an object that the collector
// scans (ACTON_STORE)
pub inline fn store(slot: anytype, v: @TypeOf(slot.*)) void {
    slot.* = v;
    after(slot, v);
}

// The barrier after a store of v into slot that store cannot make, such as a
// compare-exchange (ACTON_WBAR)
pub inline fn after(slot: anytype, v: anytype) void {
    if (incremental()) {
        dirty(@as(*const volatile ?Bits, &c.acton_gc_dirty_bits).*.?, @intFromPtr(slot));
        // v and slot stay live up to the bit
        asm volatile (""
            :
            : [v] "r" (v),
              [slot] "r" (slot),
            : .{ .memory = true });
    }
}

// Before n bytes of pointers are copied or moved into an object at dst: every
// block of the range (acton_wbar_range). The memory clobber keeps the copy
// after the bits.
pub inline fn range(dst: *const anyopaque, n: usize) void {
    if (n == 0 or !incremental()) return;
    const bits = @as(*const volatile ?Bits, &c.acton_gc_dirty_bits).*.?;
    const block = @as(usize, 1) << config.log_block;
    var p = @intFromPtr(dst) & ~(block - 1);
    while (p < @intFromPtr(dst) + n) : (p += block) dirty(bits, p);
    asm volatile ("" ::: .{ .memory = true });
}
