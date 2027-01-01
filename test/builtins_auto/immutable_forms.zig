// The functions of idict_forms.act and iset_forms.act: which form a value has,
// and whether its hash table and the nodes of its changes keep their rules.
// base/builtin/hash_table.zig has the table of an idict, slot_table.zig that
// of an iset and hash_tree.zig the changes.

const std = @import("std");
const acton = @import("acton_zig");
const common = acton.common;

const At = acton.hash_tree.At;
const Index = acton.hash_tree.Index;
const Hashable = common.Hashable;
const Word = common.Word;

pub const c = struct {
    pub extern fn B_hash(wit: *Hashable, x: Word) u64;
    pub extern fn B_serialize(x: *const anyopaque) *common.Bytes;
    pub extern fn B_deserialize(data: *common.Bytes) *anyopaque;
    pub extern fn actStrFromCString(s: [*:0]const u8) *common.Str;
    pub extern fn GC_gcollect() void;
};

pub fn collect() ?*acton.rt.NoneType {
    c.GC_gcollect();
    return null;
}

pub fn restore_iterator(data: *common.Bytes) *common.Iterator {
    return @ptrCast(@alignCast(c.B_deserialize(data)));
}

// The functions for a Value, Idict or Iset
pub fn Forms(comptime Value: type) type {
    return struct {
        const V = @FieldType(Value, "val");
        const Tree = Value.ops.Tree;
        const Changed = Value.ops.Changed;

        pub fn form(_: *Hashable, d: *const Value) i64 {
            return @intFromBool(treeOf(d) != null);
        }

        pub fn same(_: *Hashable, a: *const Value, b: *const Value) bool {
            return a == b;
        }

        pub fn shares_table(_: *Hashable, a: *const Value, b: *const Value) bool {
            return tableOf(a) == tableOf(b);
        }

        pub fn changes(_: *Hashable, d: *const Value) i64 {
            return if (treeOf(d)) |t| @intCast(t.changed) else 0;
        }

        pub fn restored(_: *Hashable, d: *const Value) *Value {
            return @ptrCast(@alignCast(c.B_deserialize(c.B_serialize(d))));
        }

        pub fn broken_rule(_: *Hashable, d: *const Value) *common.Str {
            var check: Check = .{ .hashwit = d.val.hashwit };
            (if (treeOf(d)) |t| check.changed(t, d.val.len()) else check.flat(&d.val)) catch {};
            return c.actStrFromCString(check.broken);
        }

        // The class of a tree has size 0. isChanged of an idict looks for the
        // address of that class, which only base's own Zig knows.
        fn treeOf(d: *const Value) ?*const Tree {
            const t = d.val.table orelse return null;
            return if (t.class.size == 0) @ptrCast(@alignCast(t)) else null;
        }

        fn tableOf(d: *const Value) ?*const anyopaque {
            return if (treeOf(d)) |t| t.base.table else d.val.table;
        }

        const Check = struct {
            hashwit: *Hashable,
            // The first rule that the value breaks
            broken: [*:0]const u8 = "",

            const Broken = error{Broken};

            fn rule(check: *Check, text: [*:0]const u8, holds: bool) Broken!void {
                if (holds) return;
                check.broken = text;
                return error.Broken;
            }

            fn flat(check: *Check, v: *const V) Broken!void {
                const t = v.table orelse {
                    if (V.sparse) try check.rule("fill and mask are 0 without a table", v.fill == 0 and v.mask == 0);
                    return check.rule("a value without a table is empty", v.len() == 0);
                };
                if (V.sparse) try check.rule("mask is the number of slots less one", v.mask + 1 == t.len());
                const n = try check.table(t);
                try check.rule("numelements counts the entries", n.live == v.len());
                if (V.sparse) try check.rule("fill counts the slots in use", n.used == v.fill);
            }

            const Count = struct { live: usize = 0, used: usize = 0 };
            const table = if (V.sparse) slots else indexed;

            // The entries of the table of an idict, to each of which an index leads
            fn indexed(check: *Check, t: anytype) Broken!Count {
                const size: usize = @intCast(t.size);
                try check.rule("the size is a power of two from 4 on", size >= 4 and std.math.isPowerOfTwo(size));
                try check.rule("at most two thirds are in use", t.usable >= 0 and t.nentries >= 0 and t.usable + t.nentries <= 2 * size / 3);
                const entries = t.entries()[0..@intCast(t.nentries)];
                var n: Count = .{ .used = entries.len };
                for (entries) |*e| {
                    if (e.isDeleted()) {
                        try check.rule("a deleted entry has no key", e.key == null);
                        continue;
                    }
                    n.live += 1;
                    if (size > 4) try check.hash(e);
                }
                // A table of 4 has no indices
                if (size == 4) return n;
                var found: usize = 0;
                for (t.indices()[0..size]) |ix| {
                    try check.rule("an index is that of an entry, or -1 or -2", ix >= -2 and ix < t.nentries);
                    if (ix < 0) continue;
                    try check.rule("no index leads to a deleted entry", !entries[@intCast(ix)].isDeleted());
                    found += 1;
                }
                try check.rule("each entry has one index", found == n.live);
                return n;
            }

            // The elements in the slots of the table of an iset or a set, each of
            // which its hash leads to. Slot 0 has none.
            fn slots(check: *Check, t: anytype) Broken!Count {
                const size = t.len();
                try check.rule("the size is a power of two from 8 on", size >= 8 and std.math.isPowerOfTwo(size));
                const entries = t.entries()[0..size];
                var n: Count = .{};
                for (entries[1..], 1..) |*e, slot| {
                    if (e.key == null) {
                        try check.rule("an empty slot has no hash", e.hash == 0);
                        continue;
                    }
                    n.used += 1;
                    if (e.isDeleted()) continue;
                    n.live += 1;
                    try check.hash(e);
                    // No empty slot is on the way from the hash to the entry
                    var perturb = e.hash;
                    var at = e.hash & (size - 1);
                    var steps: usize = 0;
                    while (at != slot) : (steps += 1) {
                        try check.rule("no slot on the way to an entry is empty", at == 0 or entries[at].key != null);
                        try check.rule("the hash of an entry leads to it", steps < 64 + 2 * size);
                        perturb >>= 5;
                        at = (at *% 5 +% 1 +% perturb) & (size - 1);
                    }
                }
                try check.rule("fewer than three fifths are in use", 5 * n.used < 3 * (size - 1));
                return n;
            }

            fn hash(check: *Check, e: *const V.Entry) Broken!void {
                try check.rule("an entry has the hash of its key", e.hash == c.B_hash(check.hashwit, e.key));
            }

            // A value of n entries with changes
            fn changed(check: *Check, t: *const Tree, n: usize) Broken!void {
                if (!V.sparse) try check.rule("the table of a value with changes has hashes", t.base.table.size > 4);
                _ = try check.table(t.base.table);
                const base = t.base.entries()[0..t.base.len()];
                try check.rule("the positions of the changes follow those of the table", t.next >= base.len);
                try check.rule("the shift of the root is a multiple of 5", t.shift % 5 == 0);
                const root = t.at orelse return check.rule("a value with changes has nodes", false);
                try check.rule("changed counts the changes", try check.positions(t, root, t.shift, 0) == t.changed);
                try check.rule("a value with many changes gets a new table", t.changed <= t.base.countFor(n) / 4 + 16);
                if (V.first > 0) try check.rule("no change is at position 0", changeAt(t, 0) == null);
                var live: usize = 0;
                var new: usize = 0;
                for (V.first..t.next) |pos| {
                    const change = changeAt(t, pos);
                    try check.rule("each new position has a change", change != null or pos < base.len);
                    const e = if (change) |x| &x.entry else &base[pos];
                    if (e.isDeleted() or (V.sparse and e.key == null)) continue;
                    live += 1;
                    try check.hash(e);
                    if (pos < base.len) {
                        try check.rule("a change keeps the key of the table", e.key == base[pos].key);
                    } else {
                        new += 1;
                    }
                }
                try check.rule("numelements counts the entries", live == n);
                const found = if (t.index) |index| try check.hashes(t, index, 0, 0) else 0;
                try check.rule("the index has the new entries", found == new);
            }

            // What t has at pos in place of the entry of its table
            fn changeAt(t: *const Tree, pos: usize) ?*const Changed {
                if (pos >> @intCast(t.shift) >= 32) return null;
                var node: ?*const anyopaque = t.at;
                var shift = t.shift + 5;
                while (shift > 0) {
                    shift -= 5;
                    const at: *const At = @ptrCast(@alignCast(node orelse return null));
                    node = at.child[(pos >> @intCast(shift)) & 31];
                }
                return @ptrCast(@alignCast(node));
            }

            // The number of changes below node, whose first position is from
            fn positions(check: *Check, t: *const Tree, node: *const At, shift: usize, from: usize) Broken!usize {
                var n: usize = 0;
                for (node.child, 0..) |child, k| {
                    const below = child orelse continue;
                    const pos = from + (k << @intCast(shift));
                    try check.rule("a change has a position before next", pos < t.next);
                    n += if (shift > 0) try check.positions(t, @ptrCast(@alignCast(below)), shift - 5, pos) else 1;
                }
                try check.rule("no node of positions is empty", n > 0);
                return n;
            }

            // The number of slots below node, each of which is where the hash of
            // the entry at its position leads. The low shift bits of these
            // hashes are low.
            fn hashes(check: *Check, t: *const Tree, node: *const Index, shift: usize, low: u64) Broken!usize {
                // From shift 64 on all hashes are equal, and slots is a number
                const equal = shift >= 64;
                var children: u32 = @truncate(node.children);
                var bits: u32 = @truncate(node.slots);
                try check.rule("no word of a node but a child looks like a pointer", node.children >> 32 == std.math.maxInt(u32) and node.slots >> 32 == std.math.maxInt(u32));
                try check.rule("a part of the hash has a child or a slot", if (equal) children == 0 else children & bits == 0);
                const n_children = @popCount(children);
                const words = node.words()[0 .. n_children + if (equal) bits else @popCount(bits)];
                try check.rule("no node of hashes is empty", words.len > 0);
                var n: usize = 0;
                for (words[0..n_children]) |word| {
                    const part: u64 = @ctz(children);
                    children &= children - 1;
                    n += try check.hashes(t, @ptrFromInt(word), shift + 5, low | (part << @intCast(shift)));
                }
                for (words[n_children..]) |slot| {
                    var path = low;
                    if (!equal) {
                        path |= @as(u64, @ctz(bits)) << @intCast(shift);
                        bits &= bits - 1;
                    }
                    const mask = if (shift < 59) (@as(u64, 1) << @intCast(shift + 5)) - 1 else std.math.maxInt(u64);
                    const pos: u32 = @truncate(slot);
                    try check.rule("a slot has a new position", pos >= t.base.len() and pos < t.next);
                    const change = changeAt(t, pos) orelse return check.broke("a slot has a change");
                    try check.rule("a slot has an entry that is not deleted", !change.entry.isDeleted());
                    try check.rule("a slot is where its hash leads", change.entry.hash & mask == path);
                    try check.rule("a slot has the high bits of its hash", slot >> 32 == (1 << 31) | (change.entry.hash >> 33));
                    n += 1;
                }
                try check.rule("a single slot belongs to the node above", shift == 0 or n > 1);
                return n;
            }

            fn broke(check: *Check, text: [*:0]const u8) Broken {
                check.broken = text;
                return error.Broken;
            }
        };
    };
}
