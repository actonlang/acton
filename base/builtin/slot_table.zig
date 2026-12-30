// The hash table of set and iset: one array of slots, searched with open
// addressing.
//
// A table is one object of 2^n slots, each an entry of an element and its hash.
// A slot that was never used is cleared, and a deleted one has the key deleted.
// Slot 0 holds no element: its key is the class of the table, which is the
// first word of an object, and its hash is the place where pop() goes on. So a
// table takes a power of two of bytes. A search passes slot 0 as it passes a
// deleted entry, and nothing is stored there.
//
// This file exports nothing. constant and the functions it calls run at
// compile time, where a table becomes a constant of the program.

const std = @import("std");
const common = @import("common.zig");
const hash_table = @import("hash_table.zig");
const wbar = @import("../rts/wbar.zig");

const Word = common.Word;
const Hashable = common.Hashable;
const TableClass = hash_table.TableClass;
const hashOf = hash_table.hashOf;

// The slots of the smallest table, a power of two
const min_size = 8;
const perturb_shift = 5;
// The slots per element of a new table, at least: when a full table grows, when
// one with many elements does, and in a copy
const growth: usize = 4;
const large_growth: usize = 2;
const large = 50_000;
const spread: usize = 2;

extern var B_set_tableG_classes: [64]TableClass;

// The key of a deleted entry
const deleted: Word = @ptrFromInt(1);

pub const Element = extern struct {
    key: Word,
    hash: u64,

    pub const none: Element = .{ .key = deleted, .hash = 0 };

    // Whether e holds no element, as it was deleted or never used
    pub inline fn isDeleted(e: *const Element) bool {
        return @intFromPtr(e.key) <= @intFromPtr(deleted);
    }

    pub inline fn sameValue(_: *const Element, _: *const Element) bool {
        return true;
    }

    pub const ValueEq = void;

    pub inline fn equalValue(_: *const Element, _: *const Element, _: ValueEq) bool {
        return true;
    }
};

// The slots in the order in which a hash is searched, without slot 0 as the
// first one: a search that would start there starts at the next one
const Probe = struct {
    mask: u64,
    perturb: u64,
    at: u64,

    inline fn of(hash: u64, mask: u64) Probe {
        const at = hash & mask;
        if (at != 0) return .{ .mask = mask, .perturb = hash, .at = at };
        const later = hash >> perturb_shift;
        return .{ .mask = mask, .perturb = later, .at = (later +% 1) & mask };
    }

    inline fn next(p: *Probe) void {
        p.perturb >>= perturb_shift;
        p.at = (p.at *% 5 +% p.perturb +% 1) & p.mask;
    }
};

// The table, whose first slot has the class
pub const Table = extern struct {
    class: *const TableClass,
    pop_from: u64,

    fn Layout(comptime size: usize) type {
        return extern struct {
            head: Table,
            slots: [size - 1]Element,
        };
    }

    pub inline fn entries(t: *const Table) [*]Element {
        return @ptrCast(@constCast(t));
    }

    // The number of slots
    pub inline fn len(t: *const Table) usize {
        return @intCast(t.class.size);
    }

    // The classes of the tables of 2^i slots. The collector marks the keys of
    // a small table by the bitmap descriptor of its class, and those of a
    // larger one by a mark procedure, which calls scan.
    pub fn classes(comptime name: [*:0]const u8) [64]TableClass {
        var res: [64]TableClass = undefined;
        for (&res, 0..) |*c, i| c.* = .{ .name = name, .descriptor = 0, .size = 1 << i };
        var size: usize = min_size;
        while (@sizeOf(Layout(size)) / 8 <= common.descriptor_words) : (size *= 2)
            res[@ctz(size)].descriptor = common.descriptor(Layout(size));
        return res;
    }

    pub fn scan(t: *Table, top: *anyopaque, limit: *anyopaque, env: usize) callconv(.c) *anyopaque {
        return hash_table.scanEntries(Element, t, t.class, t.entries() + 1, env, t.len() - 1, top, limit);
    }

    // An empty table of size slots, a power of two of at least min_size
    fn new(size: usize) *Table {
        return @ptrCast(@alignCast(common.make(.class, &B_set_tableG_classes[@ctz(size)], size * @sizeOf(Element))));
    }

    // A table for a set with mask that is restored, or null if there is none
    pub fn restored(mask: u64) ?*Table {
        if (mask < min_size - 1 or mask & (mask +% 1) != 0 or mask >= std.math.maxInt(i64) / @sizeOf(Element)) return null;
        return new(mask + 1);
    }

    // The entry with key, or null, in a table with mask
    inline fn find(t: *const Table, mask: u64, hashwit: *Hashable, hash: u64, key: Word) ?*Element {
        const slots = t.entries();
        var p: Probe = .of(hash, mask);
        while (true) : (p.next()) {
            const e = &slots[p.at];
            if (e.key == null) return null;
            if (e.key == key) return e;
            if (e.hash == hash and p.at != 0 and e.key != deleted and hashwit.eq(e.key, key)) return e;
        }
    }

    // The slot of a new entry with hash among slots, which have no deleted
    // entry
    inline fn freeSlot(slots: [*]const Element, mask: u64, hash: u64) usize {
        var p: Probe = .of(hash, mask);
        while (slots[p.at].key != null) p.next();
        return p.at;
    }

    // Add an entry with a key that t, which has no deleted entry, does not have
    pub inline fn put(t: *Table, mask: u64, e: Element) void {
        const slots = t.entries();
        slots[freeSlot(slots, mask, e.hash)] = e;
    }

    // A table of the entries, whose keys differ, as a constant
    fn constant(comptime from: []const Element) *const Table {
        const size = sizeOver(spread * from.len);
        @setEvalBranchQuota(1000 + 100 * size);
        // The class is a pointer of another type, which the slots cannot hold
        // at compile time, so slot 0 stands in for it here
        var slots: [size]Element = @splat(.{ .key = null, .hash = 0 });
        slots[0].key = deleted;
        for (from) |e| slots[freeSlot(&slots, size - 1, e.hash)] = e;
        const t: Layout(size) = .{
            .head = .{ .class = &B_set_tableG_classes[@ctz(size)], .pop_from = 0 },
            .slots = slots[1..].*,
        };
        return &t.head;
    }
};

// The size of a table of more than n slots
fn sizeOver(n: usize) usize {
    var size: usize = min_size;
    while (size <= n) {
        if (size > std.math.maxInt(i64) / @sizeOf(Element) / 2) common.raiseNoMemory();
        size *= 2;
    }
    return size;
}

// The fields of struct B_set and struct B_iset after the class. An iset with
// changes has a Tree of hash_tree.zig as table, and mask is 0.
pub const Slots = extern struct {
    // How to hash and compare the elements, set by the constructor
    hashwit: *Hashable,
    // null in an empty set that has none yet
    table: ?*Table = null,
    // The number of elements
    numelements: i64 = 0,
    // The number of slots that are in use or hold a deleted entry, without
    // slot 0
    fill: i64 = 0,
    // The number of slots less one, or 0 without a table
    mask: u64 = 0,

    pub const Entry = Element;

    pub inline fn len(s: *const Slots) usize {
        return @intCast(s.numelements);
    }

    // The slots of a flat set but slot 0
    pub inline fn entries(s: *const Slots) []Element {
        const t = s.table orelse return &.{};
        return t.entries()[1 .. s.mask + 1];
    }

    // The entry with key, of a flat set
    pub inline fn find(s: *const Slots, hash: u64, key: Word) ?*Element {
        if (s.mask == 0) return null;
        return s.table.?.find(s.mask, s.hashwit, hash, key);
    }

    pub inline fn lookup(s: *const Slots, key: Word) ?*Element {
        if (s.mask == 0) return null;
        return s.table.?.find(s.mask, s.hashwit, hashOf(s.hashwit, key), key);
    }

    // These change s or make a new flat set of its elements

    pub fn clear(s: *Slots) void {
        s.table = null;
        s.numelements = 0;
        s.fill = 0;
        s.mask = 0;
    }

    // Give s a table of size slots, without the deleted entries
    fn rebuild(s: *Slots, size: usize) void {
        const t: *Table = .new(size);
        // Read after the allocation, which can collect
        const from = s.entries();
        // t is filled while only a local holds it
        for (from) |e| {
            if (!e.isDeleted()) t.put(size - 1, e);
        }
        s.fill = s.numelements;
        s.mask = size - 1;
        wbar.store(&s.table, t);
    }

    // Give s its first table
    noinline fn start(s: *Slots) void {
        s.rebuild(min_size);
    }

    noinline fn grow(s: *Slots) void {
        const n = s.len();
        s.rebuild(sizeOver(n * if (n > large) large_growth else growth));
    }

    // Add an element with its hash, unless s has it
    pub inline fn add(s: *Slots, hash: u64, key: Word) void {
        if (s.mask == 0) s.start();
        const slots = s.table.?.entries();
        var p: Probe = .of(hash, s.mask);
        // The first deleted entry on the way
        var free: ?*Element = null;
        const e = while (true) : (p.next()) {
            const e = &slots[p.at];
            if (e.key == null) break e;
            if (e.key == key) return;
            if (e.key == deleted) {
                // An entry with the key can still follow
                if (free == null) free = e;
            } else if (e.hash == hash and p.at != 0 and s.hashwit.eq(e.key, key)) {
                return;
            }
        };
        s.numelements += 1;
        const to = free orelse e;
        to.hash = hash;
        wbar.store(&to.key, key);
        if (free != null) return;
        s.fill += 1;
        if (@as(u64, @intCast(s.fill)) * 5 >= s.mask * 3) s.grow();
    }

    // Delete e, an entry of s
    pub inline fn delete(s: *Slots, e: *Element) void {
        e.* = .none;
        s.numelements -= 1;
    }

    // Delete the entry with key. Whether there was one.
    pub inline fn discard(s: *Slots, hash: u64, key: Word) bool {
        s.delete(s.find(hash, key) orelse return false);
        return true;
    }

    // Take any element out of s, which has some. The search goes on where the
    // last one ended, so that emptying s takes one walk over its table.
    pub fn pop(s: *Slots) Word {
        const t = s.table.?;
        var i = t.pop_from & s.mask;
        while (i == 0 or t.entries()[i].isDeleted()) i = (i + 1) & s.mask;
        const e = &t.entries()[i];
        const key = e.key;
        s.delete(e);
        t.pop_from = i + 1;
        return key;
    }

    // The rest takes another flat set, which hashes an element as s does.

    // These change s. They walk the table of the other set, or the smaller of
    // the two if the result allows either.

    pub inline fn addAll(s: *Slots, other: *const Slots) void {
        if (s == other) return;
        for (other.entries()) |*e| {
            if (!e.isDeleted()) s.add(e.hash, e.key);
        }
    }

    // Delete the elements of s whose presence in other is in
    fn deleteWhere(s: *Slots, other: *const Slots, in: bool) void {
        for (s.entries()) |*e| {
            if (!e.isDeleted() and (other.find(e.hash, e.key) != null) == in) s.delete(e);
        }
    }

    // Delete the elements that other has
    pub inline fn discardAll(s: *Slots, other: *const Slots) void {
        if (s == other) {
            s.clear();
        } else if (other.mask > s.mask) {
            s.deleteWhere(other, true);
        } else {
            for (other.entries()) |*e| {
                if (!e.isDeleted()) _ = s.discard(e.hash, e.key);
            }
        }
    }

    // Delete the elements that other does not have
    pub inline fn keepAll(s: *Slots, other: *const Slots) void {
        if (s == other) return;
        if (s.mask <= other.mask) return s.deleteWhere(other, false);
        // The elements of s, not those of other that equal them
        var res: Slots = .{ .hashwit = s.hashwit };
        for (other.entries()) |*e| {
            if (e.isDeleted()) continue;
            const found = s.find(e.hash, e.key) orelse continue;
            res.add(found.hash, found.key);
        }
        s.numelements = res.numelements;
        s.fill = res.fill;
        s.mask = res.mask;
        wbar.store(&s.table, res.table);
    }

    // Delete the elements that other has, and add those that only other has
    pub inline fn toggleAll(s: *Slots, other: *const Slots) void {
        if (s == other) return s.clear();
        for (other.entries()) |*e| {
            if (!e.isDeleted() and !s.discard(e.hash, e.key)) s.add(e.hash, e.key);
        }
    }

    // The elements that a and b have in common, in a table of their own. They
    // are those of the operand with the smaller table.
    pub fn both(a: *const Slots, b: *const Slots) Slots {
        if (b.mask < a.mask) return both(b, a);
        var res: Slots = .{ .hashwit = a.hashwit };
        for (a.entries()) |*e| {
            if (!e.isDeleted() and b.find(e.hash, e.key) != null) res.add(e.hash, e.key);
        }
        return res;
    }

    // Whether b has every element of a
    pub fn isPart(a: *const Slots, b: *const Slots) bool {
        for (a.entries()) |*e| {
            if (!e.isDeleted() and b.find(e.hash, e.key) == null) return false;
        }
        return true;
    }

    pub fn equal(a: *const Slots, b: *const Slots) bool {
        if (a.numelements != b.numelements) return false;
        return if (b.mask > a.mask) isPart(a, b) else isPart(b, a);
    }

    // Whether a and b have no element in common
    pub fn isApart(a: *const Slots, b: *const Slots) bool {
        if (b.mask > a.mask) return isApart(b, a);
        for (b.entries()) |*e| {
            if (!e.isDeleted() and a.find(e.hash, e.key) != null) return false;
        }
        return true;
    }

    // The rest is for hash_tree.zig ///////////////////////////////////////////

    // The position of an entry is its slot, and slot 0 has none
    pub const first = 1;
    // Whether many positions have none
    pub const sparse = true;

    pub inline fn isChanged(s: *const Slots) bool {
        return s.mask == 0 and s.table != null;
    }

    // Every entry holds its hash
    pub inline fn hasHashes(_: *const Slots) bool {
        return true;
    }

    // The value of n elements in tree
    pub fn ofChanges(hashwit: *Hashable, n: usize, tree: *const anyopaque) Slots {
        return .{ .hashwit = hashwit, .table = @ptrCast(@alignCast(@constCast(tree))), .numelements = @intCast(n) };
    }

    // An empty set with room for n elements
    pub fn sized(hashwit: *Hashable, n: usize) Slots {
        var res: Slots = .{ .hashwit = hashwit };
        res.rebuild(sizeOver(spread * n));
        return res;
    }

    // Add an entry with a key that s does not have. s has room for it and no
    // deleted entry.
    pub inline fn addNew(s: *Slots, e: Element) void {
        s.table.?.put(s.mask, e);
        s.numelements += 1;
        s.fill += 1;
    }

    // A copy of a flat set in a table of its own, with the same slots unless
    // most of them are empty. It has no more room, as a table grows with its
    // elements.
    pub fn copied(s: *const Slots, _: usize) Slots {
        var res = s.*;
        if (s.numelements == 0) {
            res.clear();
        } else if (8 * s.len() < s.mask + 1) {
            res.rebuild(sizeOver(spread * s.len()));
        } else {
            const t: *Table = .new(s.mask + 1);
            @memcpy(t.entries()[1 .. s.mask + 1], s.entries());
            res.table = t;
        }
        return res;
    }

    pub fn constant(comptime hashwit: *Hashable, comptime from: []const Element) Slots {
        if (from.len == 0) return .{ .hashwit = hashwit };
        return .{
            .hashwit = hashwit,
            .table = @constCast(Table.constant(from)),
            .numelements = from.len,
            .fill = from.len,
            .mask = sizeOver(spread * from.len) - 1,
        };
    }

    // The table that a tree has the changes of
    pub const Base = extern struct {
        table: *const Table,

        pub inline fn of(s: *const Slots) Base {
            return .{ .table = s.table.? };
        }

        // The number of positions
        pub inline fn len(b: Base) usize {
            return b.table.len();
        }

        // A value of n elements can have a part of this number as changes
        pub inline fn countFor(_: Base, n: usize) usize {
            return n;
        }

        pub inline fn entries(b: Base) [*]Element {
            return b.table.entries();
        }

        // The entry with key, and its position in pos
        pub inline fn find(b: Base, hashwit: *Hashable, hash: u64, key: Word, pos: *usize) ?*Element {
            const e = b.table.find(b.len() - 1, hashwit, hash, key) orelse return null;
            pos.* = e - b.entries();
            return e;
        }
    };
};
