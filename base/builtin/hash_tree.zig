// The immutable values over the hash table of hash_table.zig: the forms of an
// idict and the operations on them, for entries with a value and for entries
// without one, as an immutable set would have.
//
// An operator that changes few entries of a large value makes one that keeps
// the hash table of its operand and holds the changes in trees, in the way of
// a persistent hash trie (Bagwell 2001).
//
// A table, a node, an entry or a tree object is filled while only a local
// variable holds it, so the stores into it need no write barrier.
//
// This file exports nothing.

const std = @import("std");
const common = @import("common.zig");
const hash_table = @import("hash_table.zig");

const Word = common.Word;
const Class = common.Class;
const Hashable = common.Hashable;
const TableClass = hash_table.TableClass;
const alloc = common.alloc;
const keep = common.keep;
const hashOf = hash_table.hashOf;
const sameHashing = hash_table.sameHashing;
const sizeFor = hash_table.sizeFor;
const init_size = hash_table.init_size;

const bits = 5;
// The children of a node
const width = 1 << bits;
const hash_bits = 64;
// A change of at most this many entries copies the table
const copy_limit = 16;
// A change of up to 1 / few of the entries is made in a tree
const few = 8;
// A new table is made at base / new_table changes
const new_table = 4;

extern var B_IndexErrorG_methods: Class;

const Shift = u6;

// A node of the tree of changes by position: nodes, or at shift 0 changed
// entries. null stands for no change.
const At = extern struct {
    child: [width]?*const anyopaque,

    inline fn node(n: *const At, k: usize) ?*const At {
        return @ptrCast(@alignCast(n.child[k]));
    }
};

inline fn childOf(pos: usize, shift: Shift) usize {
    return (pos >> shift) & (width - 1);
}

// A node of the trie of positions by hash, at a shift of the hash: a child for
// each bit of the hash at shift that children has, and a slot for each that
// slots has. words follow slots, the children in the order of their bits and
// then the slots. A slot is bit 63, the high 31 bits of the hash at bits 32 to
// 62, and a position. The high 32 bits of children and slots are set, so that
// no word but a child looks like a pointer to the collector. At shift
// hash_bits or more all hashes are equal, and slots holds the number of slots.
const Index = extern struct {
    children: u64,
    slots: u64,

    const high = @as(u64, std.math.maxInt(u32)) << 32;

    inline fn words(n: *const Index) [*]u64 {
        return @ptrCast(@constCast(@as([*]const Index, @ptrCast(n)) + 1));
    }

    inline fn child(n: *const Index, k: usize) *const Index {
        return @ptrFromInt(n.words()[k]);
    }

    fn new(children: u64, slots: u64, n: usize) *Index {
        // Memory that the collector scans, for words that are pointers or not
        const node: *Index = @ptrCast(@alignCast(common.elems(2 + n).ptr));
        node.* = .{ .children = children | high, .slots = slots | high };
        return node;
    }

    // The number of words of a node at shift
    fn len(n: *const Index, shift: u8) usize {
        return if (shift < hash_bits) count(n.children) + count(n.slots) else @as(u32, @truncate(n.slots));
    }

    // This node, which has old words, with the n of them from from on replaced
    // by with, or by nothing
    fn splice(node: *const Index, children: u64, slots: u64, old: usize, from: usize, n: usize, with: ?u64) *const Index {
        const with_n = @intFromBool(with != null);
        const res = new(children, slots, old - n + with_n);
        const to = res.words();
        const rest = from + n;
        @memcpy(to[0..from], node.words()[0..from]);
        if (with) |word| to[from] = word;
        @memcpy(to[from + with_n ..][0 .. old - rest], node.words()[rest..old]);
        return res;
    }
};

// The number of children or slots in the low half of word
inline fn count(word: u64) usize {
    return @popCount(@as(u32, @truncate(word)));
}

// The bit in children or slots of hash at shift
inline fn bitOf(hash: u64, shift: u8) u64 {
    return @as(u64, 1) << @as(u5, @truncate(hash >> @intCast(shift)));
}

inline fn slotOf(hash: u64, pos: usize) u64 {
    return (1 << 63) | ((hash >> 33) << 32) | pos;
}

inline fn posOf(slot: u64) usize {
    return @as(u32, @truncate(slot));
}

// The values with entries of type Entry and the class struct class, called name
pub fn Values(comptime Entry: type, comptime name: []const u8, comptime class: *Class) type {
    return struct {
        pub const Table = hash_table.Table(Entry);
        pub const Value = hash_table.Header(Entry);

        // An entry outside a table
        const Changed = extern struct {
            class: *const TableClass = &changed_class,
            entry: Entry,
        };

        const changed_class: TableClass = .{
            .name = name ++ " entry",
            .descriptor = common.descriptor(Changed),
            .size = 0,
        };

        const tree_class: TableClass = .{
            .name = name ++ " tree",
            .descriptor = common.descriptor(Tree),
            .size = 0,
        };

        const deleted: Changed = .{ .entry = .none };

        // The entries of a value with changes. An entry has a position, and
        // the entries follow each other by position in an iteration. The
        // entries of base, the table that the changes started from, have the
        // positions 0 to base.nentries - 1. at holds what differs from base:
        // replaced entries, marks of deleted ones and the new entries, which
        // come after those of base. index holds the positions of the new
        // entries.
        pub const Tree = extern struct {
            class: *const TableClass = &tree_class,
            // In the place of the size of a table
            size: i64 = 0,
            base: *const Table,
            at: ?*const At = null,
            index: ?*const Index = null,
            // The first unused position
            next: usize,
            // The number of positions that at holds
            changed: usize = 0,
            // Of the root of at
            shift: usize = 0,

            comptime {
                std.debug.assert(@offsetOf(Tree, "size") == @offsetOf(Table, "size"));
            }

            // The tree that a change of d, which has more than init_size
            // entries, starts from. A flat d is the base of the tree.
            fn open(d: *const Value) Tree {
                if (isChanged(d)) return treeOf(d).*;
                const t = d.table.?;
                return .{ .base = t, .next = @intCast(t.nentries) };
            }

            inline fn baseLen(t: *const Tree) usize {
                return @intCast(t.base.nentries);
            }

            inline fn rootShift(t: *const Tree) Shift {
                return @intCast(t.shift);
            }

            // What t has at pos in place of the entry of its table
            fn get(t: *const Tree, pos: usize) ?*const Changed {
                var shift = t.rootShift();
                if (pos >> shift >= width) return null;
                var node = t.at orelse return null;
                while (shift > 0) : (shift -= bits)
                    node = node.node(childOf(pos, shift)) orelse return null;
                return @ptrCast(@alignCast(node.child[childOf(pos, 0)]));
            }

            // The entry at pos, which can be deleted
            inline fn entryAt(t: *const Tree, pos: usize) *const Entry {
                return if (t.get(pos)) |changed| &changed.entry else &t.base.entries()[pos];
            }

            // Give the root of at the shift, which is at least its own
            fn raise(t: *Tree, shift: usize) void {
                while (t.shift < shift) : (t.shift += bits) {
                    const at = t.at orelse continue;
                    const above = alloc(At);
                    above.child[0] = at;
                    t.at = keep(above);
                }
            }

            fn set(t: *Tree, pos: usize, e: *const Changed) void {
                var shift = t.rootShift();
                while (pos >> shift >= width) shift += bits;
                t.raise(shift);
                var added = false;
                t.at = setIn(t.at, shift, pos, e, &added);
                t.changed += @intFromBool(added);
            }

            // node, which is at shift, with e at pos. added is set if it had
            // nothing there.
            fn setIn(node: ?*const At, shift: Shift, pos: usize, e: *const Changed, added: *bool) *const At {
                const k = childOf(pos, shift);
                const old = if (node) |n| n.child[k] else null;
                var child: *const anyopaque = e;
                if (shift > 0)
                    child = setIn(@ptrCast(@alignCast(old)), shift - bits, pos, e, added)
                else
                    added.* = old == null;
                const res = alloc(At);
                if (node) |n| res.* = n.*;
                res.child[k] = child;
                return keep(res);
            }

            // The new entry with key, and its position in pos
            fn findNew(t: *const Tree, wit: *Hashable, hash: u64, key: Word, pos: *usize) ?*const Entry {
                const want = slotOf(hash, 0) >> 32;
                var node = t.index orelse return null;
                var shift: u8 = 0;
                const slots = while (shift < hash_bits) : (shift += bits) {
                    const bit = bitOf(hash, shift);
                    if (node.children & bit != 0) {
                        node = node.child(count(node.children & (bit - 1)));
                        continue;
                    }
                    if (node.slots & bit == 0) return null;
                    const k = count(node.children) + count(node.slots & (bit - 1));
                    break node.words()[k..][0..1];
                } else node.words()[0..node.len(shift)];
                for (slots) |slot| {
                    if (slot >> 32 != want) continue;
                    const e = &t.get(posOf(slot)).?.entry;
                    if (e.key == key or (e.hash == hash and wit.eq(key, e.key))) {
                        pos.* = posOf(slot);
                        return e;
                    }
                }
                return null;
            }

            // node, which is at shift, with the slot of a new key
            fn addSlot(t: *const Tree, from: ?*const Index, shift: u8, hash: u64, slot: u64) *const Index {
                const equal = shift >= hash_bits;
                const bit = if (equal) 1 else bitOf(hash, shift);
                const node = from orelse {
                    const res = Index.new(0, bit, 1);
                    res.words()[0] = slot;
                    return res;
                };
                const n = node.len(shift);
                if (equal) return node.splice(0, n + 1, n, n, 0, slot);
                const c = count(node.children & (bit - 1));
                if (node.children & bit != 0) {
                    const child = t.addSlot(node.child(c), shift + bits, hash, slot);
                    return node.splice(node.children, node.slots, n, c, 1, @intFromPtr(child));
                }
                const s = count(node.children) + count(node.slots & (bit - 1));
                if (node.slots & bit == 0)
                    return node.splice(node.children, node.slots | bit, n, s, 0, slot);
                // The slot of another key is there, and both go into a child
                const other = node.words()[s];
                const other_hash = t.get(posOf(other)).?.entry.hash;
                const one = t.addSlot(null, shift + bits, other_hash, other);
                const two = t.addSlot(one, shift + bits, hash, slot);
                const res = Index.new(node.children | bit, node.slots & ~bit, n);
                const to = res.words();
                const words = node.words();
                @memcpy(to[0..c], words[0..c]);
                to[c] = @intFromPtr(two);
                @memcpy(to[c + 1 .. s + 1], words[c..s]);
                @memcpy(to[s + 1 .. n], words[s + 1 .. n]);
                return res;
            }

            // The entry with key, and its position in pos. A pointer is
            // returned in a register, where a struct or an optional number
            // goes through memory, which took longer.
            fn find(t: *const Tree, wit: *Hashable, hash: u64, key: Word, pos: *usize) ?*const Entry {
                const found = t.base.search(wit, hash, key, false);
                if (found.entry) |e| {
                    pos.* = found.ix;
                    const changed = t.get(found.ix) orelse return e;
                    if (!changed.entry.isDeleted()) return &changed.entry;
                }
                return t.findNew(wit, hash, key, pos);
            }

            fn append(t: *Tree, e: Entry) void {
                // A slot has 32 bits for the position
                if (t.next > std.math.maxInt(u32))
                    common.raise(&B_IndexErrorG_methods, name ++ ": too many entries");
                const pos = t.next;
                t.next += 1;
                t.set(pos, common.new(Changed{ .entry = e }));
                t.index = t.addSlot(t.index, 0, e.hash, slotOf(e.hash, pos));
            }

            // Give old, the entry at pos, the value of e
            fn replace(t: *Tree, pos: usize, old: *const Entry, e: *const Entry) void {
                var entry = e.*;
                entry.hash = old.hash;
                entry.key = old.key;
                t.set(pos, common.new(Changed{ .entry = entry }));
            }

            fn delete(t: *Tree, pos: usize, old: *const Entry) void {
                t.set(pos, &deleted);
                if (pos >= t.baseLen())
                    t.index = removeSlot(t.index.?, 0, old.hash, pos);
            }

            // The value of n entries in t, which was made from a. It gets a
            // new table when t holds many changes, so that a chain of changes
            // makes one in every base / new_table of them.
            fn value(t: *const Tree, n: usize, a: *Value) *Value {
                if (t.at == (if (isChanged(a)) treeOf(a).at else null)) return a;
                if (n == 0) return newValue(a.hashwit, 0, null);
                if (t.changed <= t.baseLen() / new_table + copy_limit)
                    return newValue(a.hashwit, n, @ptrCast(common.new(t.*)));
                const d = valueOf(a.hashwit, n, @ptrCast(t));
                return newValue(a.hashwit, n, tableOf(&d, 0));
            }
        };

        // node, which is at shift, without the slot of the entry at pos. null
        // if it was the only one. A child that is left with one slot gives it
        // to its parent.
        fn removeSlot(node: *const Index, shift: u8, hash: u64, pos: usize) ?*const Index {
            const n = node.len(shift);
            if (n == 1 and count(node.children) == 0) return null;
            const words = node.words();
            if (shift >= hash_bits) {
                var k: usize = 0;
                while (posOf(words[k]) != pos) k += 1;
                return node.splice(0, n - 1, n, k, 1, null);
            }
            const bit = bitOf(hash, shift);
            const s = count(node.children) + count(node.slots & (bit - 1));
            if (node.slots & bit != 0)
                return node.splice(node.children, node.slots & ~bit, n, s, 1, null);
            // A child has at least two slots below it, so one is left
            const c = count(node.children & (bit - 1));
            const child = removeSlot(node.child(c), shift + bits, hash, pos).?;
            if (count(child.children) != 0 or child.len(shift + bits) != 1)
                return node.splice(node.children, node.slots, n, c, 1, @intFromPtr(child));
            const res = Index.new(node.children & ~bit, node.slots | bit, n);
            const to = res.words();
            @memcpy(to[0..c], words[0..c]);
            @memcpy(to[c .. s - 1], words[c + 1 .. s]);
            to[s - 1] = child.words()[0];
            @memcpy(to[s..n], words[s..n]);
            return res;
        }

        // Values //////////////////////////////////////////////////////////////

        pub inline fn isChanged(d: *const Value) bool {
            const t = d.table orelse return false;
            return t.size == 0;
        }

        inline fn treeOf(d: *const Value) *const Tree {
            return @ptrCast(@alignCast(d.table.?));
        }

        fn valueOf(wit: *Hashable, n: usize, t: ?*const Table) Value {
            return .{ .class = class, .hashwit = wit, .numelements = @intCast(n), .table = @constCast(t) };
        }

        pub fn newValue(wit: *Hashable, n: usize, t: ?*const Table) *Value {
            return common.new(valueOf(wit, n, t));
        }

        // The flat value of the entries, whose keys differ and which hold the
        // hashes of their keys, as a constant
        pub fn constant(comptime wit: *Hashable, comptime entries: []const Entry) *const Value {
            return comptime newValue(wit, entries.len, if (entries.len > 0) Table.constant(entries) else null);
        }

        // Whether the entries of d hold the hashes of their keys, which the
        // entries of a table of init_size buckets may not
        fn hasHashes(d: *const Value) bool {
            const t = d.table orelse return false;
            return t.size != init_size;
        }

        // The entry of d, which has changes, with key
        noinline fn findChanged(d: *const Value, key: Word) ?*const Entry {
            var pos: usize = undefined;
            return treeOf(d).find(d.hashwit, hashOf(d.hashwit, key), key, &pos);
        }

        // The entry of d with key. A flat value is looked up as a dict is, and
        // the lookup in the trees is out of line to keep the frame of this one
        // small.
        pub inline fn lookup(d: *const Value, key: Word) ?*const Entry {
            const t = d.table orelse return null;
            if (t.size == 0) return findChanged(d, key);
            return t.find(d.hashwit, t.hashFor(d.hashwit, key), key);
        }

        // The entry of d with the key of e. hashed tells whether e holds the
        // hash that d has for the key.
        fn findEntry(d: *const Value, e: *const Entry, hashed: bool) ?*const Entry {
            const t = d.table orelse return null;
            const hash = if (hashed) e.hash else if (hasHashes(d)) hashOf(d.hashwit, e.key) else 0;
            if (!isChanged(d)) return t.find(d.hashwit, hash, e.key);
            var pos: usize = undefined;
            return treeOf(d).find(d.hashwit, hash, e.key, &pos);
        }

        // Iteration ///////////////////////////////////////////////////////////

        // struct B_IteratorD_idict in idict.h
        pub const Iter = extern struct {
            class: *const common.IteratorClass(Iter, Value),
            src: *const Value,
            nxt: i64,
            end: i64,
            run_end: i64,
            base: usize,
            leaf: usize,

            // Sets every field but class. The entries of a flat src are one
            // run.
            pub fn start(it: *Iter, src: *const Value) void {
                it.src = src;
                it.nxt = 0;
                it.run_end = 0;
                it.base = 0;
                it.leaf = 0;
                it.end = 0;
                const t = src.table orelse return;
                if (t.size != 0) {
                    it.end = t.nentries;
                    it.run_end = t.nentries;
                    it.base = @intFromPtr(t.entries());
                } else {
                    it.end = @intCast(treeOf(src).next);
                }
            }

            // Whether src has positions from nxt on, and if so, a run of them
            // set in run_end, base and leaf
            fn startRun(it: *Iter) bool {
                if (it.nxt >= it.end) return false;
                if (!isChanged(it.src)) {
                    // it was restored
                    const nxt = it.nxt;
                    it.start(it.src);
                    it.nxt = nxt;
                    return nxt < it.end;
                }
                const t = treeOf(it.src);
                const nxt: usize = @intCast(it.nxt);
                it.base = @intFromPtr(t.base.entries());
                it.leaf = 0;
                var shift = t.rootShift();
                var end = t.next;
                if (nxt >> shift < width) {
                    // The run ends with the leaf, or with the missing node
                    var node = t.at;
                    while (shift > 0) : (shift -= bits)
                        node = (node orelse break).node(childOf(nxt, shift));
                    if (node) |leaf| it.leaf = @intFromPtr(leaf);
                    end = @min(end, (((nxt >> shift) | (width - 1)) + 1) << shift);
                }
                it.run_end = @intCast(end);
                return true;
            }

            // The entry at pos, which is in the run
            inline fn entryAt(it: *const Iter, pos: i64) *const Entry {
                const i: usize = @intCast(pos);
                const e: *const Entry = @ptrFromInt(it.base +% i *% @sizeOf(Entry));
                if (it.leaf == 0) return e;
                // Whether an entry is changed is hard to predict, so this is no
                // branch
                const leaf: *const At = @ptrFromInt(it.leaf);
                const changed: ?*const Changed = @ptrCast(@alignCast(leaf.child[childOf(i, 0)]));
                if (changed) |c| {
                    @branchHint(.unpredictable);
                    return &c.entry;
                } else {
                    @branchHint(.unpredictable);
                    return e;
                }
            }

            // Move nxt to the next entry that is not deleted. Whether there is
            // one. Out of line, so that the common step of an iteration needs
            // no frame.
            noinline fn seek(it: *Iter) bool {
                while (it.nxt < it.run_end or it.startRun()) {
                    if (!it.entryAt(it.nxt).isDeleted()) return true;
                    it.nxt += 1;
                }
                return false;
            }

            // The next entry, or null if the run is at its end or the entry is
            // deleted
            inline fn step(it: *Iter) ?*const Entry {
                const pos = it.nxt;
                if (pos >= it.run_end) return null;
                const e = it.entryAt(pos);
                if (e.isDeleted()) return null;
                it.nxt = pos + 1;
                return e;
            }

            pub inline fn next(it: *Iter) ?*const Entry {
                return it.step() orelse if (it.seek()) it.step() else null;
            }

            // The rest of a __next__ that found no entry with step
            noinline fn nextAfterSeek(it: *Iter, out: *Word) bool {
                return it.nxt < it.end and it.seek() and it.class.__next__(it, out);
            }

            // __next__ of an iterator that gives read of each entry
            pub fn Next(comptime read: anytype) type {
                return struct {
                    pub fn next(it: *Iter, out: *Word) callconv(.c) bool {
                        const e = it.step() orelse return it.nextAfterSeek(out);
                        out.* = read(e);
                        return true;
                    }
                };
            }
        };

        inline fn iterate(d: *const Value) Iter {
            var it: Iter = undefined;
            it.start(d);
            return it;
        }

        // Tables //////////////////////////////////////////////////////////////

        // A table with the entries of d, without deleted ones, and with room
        // for more entries
        pub fn tableOf(d: *const Value, room: usize) *Table {
            const size = sizeFor(len(d) + room, init_size);
            if (!isChanged(d)) return .rebuilt(d, size);
            const t: *Table = .init(size);
            var it = iterate(d);
            while (it.next()) |e| t.append(t.freeBucket(e.hash), e.*);
            return t;
        }

        inline fn len(d: *const Value) usize {
            return @intCast(d.numelements);
        }

        // A flat value that is being built. d has its entries, in a table that
        // no other value holds if own is set.
        pub const Draft = struct {
            d: Value,
            own: bool,

            pub fn empty(wit: *Hashable) Draft {
                return .{ .d = valueOf(wit, 0, null), .own = true };
            }

            // One with the entries of a, and with room for more if it copies
            // them
            fn open(a: *const Value, room: usize) Draft {
                var w: Draft = .{ .d = a.*, .own = false };
                if (isChanged(a)) {
                    w.d.table = tableOf(a, room);
                    w.own = true;
                }
                return w;
            }

            // Give w a table of its own with room for more entries, at the
            // same indices unless it lacks the room
            fn takeTable(w: *Draft, room: usize) void {
                if (w.d.table) |t| {
                    if (t.usable >= room) {
                        if (!w.own) w.d.table = t.copy();
                        w.own = true;
                        return;
                    }
                }
                w.d.table = .rebuilt(&w.d, sizeFor(len(&w.d) + room, init_size));
                w.own = true;
            }

            fn hashFor(w: *const Draft, e: *const Entry, hashed: bool) u64 {
                const t = w.d.table orelse return 0;
                if (t.size == init_size) return 0;
                return if (hashed) e.hash else hashOf(w.d.hashwit, e.key);
            }

            // The entry with the key of e
            fn find(w: *const Draft, e: *const Entry, hashed: bool) ?*Entry {
                const t = w.d.table orelse return null;
                return t.find(w.d.hashwit, w.hashFor(e, hashed), e.key);
            }

            // old, an entry of w, in a table of w's own
            fn ownEntry(w: *Draft, old: *Entry) *Entry {
                if (w.own) return old;
                const ix = w.d.table.?.indexOf(old);
                w.takeTable(0);
                return &w.d.table.?.entries()[ix];
            }

            // Add an entry with the key and value of e, whose key w does not
            // have. room is the number of entries that w is expected to get,
            // this one included.
            fn append(w: *Draft, e: *const Entry, hashed: bool, room: usize) void {
                if (!w.own or w.d.table == null or w.d.table.?.usable == 0)
                    w.takeTable(@max(room, 1));
                var entry = e.*;
                entry.hash = w.hashFor(e, hashed);
                const t = w.d.table.?;
                t.append(t.freeBucket(entry.hash), entry);
                w.d.numelements += 1;
            }

            // Give old, an entry of w, the value of e
            fn replace(w: *Draft, old: *Entry, e: *const Entry) void {
                if (old.sameValue(e)) return;
                w.ownEntry(old).value = e.value;
            }

            // Delete old, an entry of w
            fn delete(w: *Draft, old: *Entry) void {
                const e = w.ownEntry(old);
                const t = w.d.table.?;
                if (t.size > init_size) t.clearBucket(t.bucketOf(e.hash, t.indexOf(e)));
                e.* = .none;
                w.d.numelements -= 1;
            }

            // Add an entry, or replace the one with its key
            pub fn put(w: *Draft, entry: Entry, room: usize) void {
                var e = entry;
                e.hash = w.hashFor(&e, false);
                if (w.find(&e, true)) |old| {
                    if (@hasField(Entry, "value")) old.value = e.value;
                    return;
                }
                // A table that grows from init_size buckets needs the hash
                const hashed = w.d.table != null and w.d.table.?.size > init_size;
                w.append(&e, hashed, room);
            }

            // The value of w, which was made from a
            fn value(w: *Draft, a: *Value) *Value {
                if (!w.own) return a;
                const n = len(&w.d);
                if (n == 0) return newValue(w.d.hashwit, 0, null);
                const t = w.d.table.?;
                const size = sizeFor(n, init_size);
                if (2 * n < t.nentries or 4 * size <= t.size)
                    w.d.table = .rebuilt(&w.d, size);
                return newValue(w.d.hashwit, n, w.d.table);
            }
        };

        // Operators ///////////////////////////////////////////////////////////

        // Whether a change of n of the entries of a is made in a tree
        fn isFew(a: *const Value, n: usize) bool {
            return len(a) > copy_limit and n <= len(a) / few + 1;
        }

        // The entries of an operand b in an operation on a
        const Operand = struct {
            it: Iter,
            wit: *Hashable,
            // Whether the entries hold the hashes that a has for their keys
            hashed: bool,

            fn of(a: *const Value, b: *const Value) Operand {
                return .{
                    .it = iterate(b),
                    .wit = a.hashwit,
                    .hashed = hasHashes(b) and sameHashing(a.hashwit, b.hashwit),
                };
            }

            // The next entry, with its hash for a
            inline fn next(o: *Operand) ?Entry {
                var e = (o.it.next() orelse return null).*;
                if (!o.hashed) e.hash = hashOf(o.wit, e.key);
                return e;
            }
        };

        // The entries of a, with the values of b for the keys that both have,
        // and then the entries of b with other keys
        pub fn either(a: *Value, b: *Value) *Value {
            if (b.numelements == 0 or a == b) return a;
            if (a.numelements == 0) return b;
            var room = len(b);
            var from: Operand = .of(a, b);
            if (isFew(a, room)) {
                var t: Tree = .open(a);
                var n = len(a);
                while (from.next()) |e| {
                    var pos: usize = undefined;
                    if (t.find(a.hashwit, e.hash, e.key, &pos)) |old| {
                        if (!old.sameValue(&e)) t.replace(pos, old, &e);
                    } else {
                        t.append(e);
                        n += 1;
                    }
                }
                return t.value(n, a);
            }
            var w: Draft = .open(a, room);
            while (from.it.next()) |e| : (room -= 1) {
                if (w.find(e, from.hashed)) |old|
                    w.replace(old, e)
                else
                    w.append(e, from.hashed, room);
            }
            return w.value(a);
        }

        // The entries of a whose key is in b, if in is set, or else not in b.
        // They are at most limit.
        fn select(a: *Value, b: *const Value, in: bool, limit: usize) *Value {
            var w: Draft = .empty(a.hashwit);
            const hashed = hasHashes(a);
            const same = hashed and hasHashes(b) and sameHashing(a.hashwit, b.hashwit);
            var it = iterate(a);
            while (it.next()) |e| {
                if ((findEntry(b, e, same) != null) == in)
                    w.append(e, hashed, limit - len(&w.d));
            }
            return if (w.d.numelements == a.numelements) a else w.value(a);
        }

        // The entries of a whose key is not in b
        pub fn without(a: *Value, b: *Value) *Value {
            if (a.numelements == 0 or b.numelements == 0) return a;
            const is_few = isFew(a, len(b));
            if (len(b) > len(a) or (len(a) > copy_limit and !is_few))
                return select(a, b, false, len(a));
            var from: Operand = .of(a, b);
            if (is_few) {
                var t: Tree = .open(a);
                var n = len(a);
                while (from.next()) |e| {
                    var pos: usize = undefined;
                    const old = t.find(a.hashwit, e.hash, e.key, &pos) orelse continue;
                    t.delete(pos, old);
                    n -= 1;
                }
                return t.value(n, a);
            }
            var w: Draft = .open(a, 0);
            while (from.it.next()) |e| w.delete(w.find(e, from.hashed) orelse continue);
            return w.value(a);
        }

        // The entries of a whose key is in b
        pub fn both(a: *Value, b: *Value) *Value {
            if (a.numelements == 0 or a == b) return a;
            if (b.numelements == 0) return newValue(a.hashwit, 0, null);
            if (!isFew(a, len(b))) return select(a, b, true, @min(len(a), len(b)));
            // The few entries of b are looked up in a and then put in the order
            // of a
            const t: Tree = .open(a);
            const positions = common.pointerFree(usize, len(b));
            var n: usize = 0;
            var from: Operand = .of(a, b);
            while (from.next()) |e| {
                if (t.find(a.hashwit, e.hash, e.key, &positions[n]) != null) n += 1;
            }
            std.mem.sortUnstable(usize, positions[0..n], {}, std.sort.asc(usize));
            var w: Draft = .empty(a.hashwit);
            for (positions[0..n], 0..) |pos, i| w.append(t.entryAt(pos), true, n - i);
            return w.value(a);
        }

        // The entries of a whose key is not in b, and then those of b whose key
        // is not in a
        pub fn oneOf(a: *Value, b: *Value) *Value {
            if (b.numelements == 0) return a;
            if (a.numelements == 0) return b;
            var room = len(b);
            var from: Operand = .of(a, b);
            if (isFew(a, room)) {
                var t: Tree = .open(a);
                var n = len(a);
                while (from.next()) |e| {
                    var pos: usize = undefined;
                    if (t.find(a.hashwit, e.hash, e.key, &pos)) |old| {
                        t.delete(pos, old);
                        n -= 1;
                    } else {
                        t.append(e);
                        n += 1;
                    }
                }
                return t.value(n, a);
            }
            var w: Draft = .open(a, room);
            while (from.it.next()) |e| : (room -= 1) {
                if (w.find(e, from.hashed)) |old|
                    w.delete(old)
                else
                    w.append(e, from.hashed, room);
            }
            return w.value(a);
        }

        // Comparisons /////////////////////////////////////////////////////////

        // Whether d has the key of e with an equal value. An entry that holds
        // the same object as value in both is equal without a comparison, in
        // every form, as the parts are that two values share.
        fn hasEntry(d: *const Value, e: *const Entry, hashed: bool, wit: *common.Eq) bool {
            const other = findEntry(d, e, hashed) orelse return false;
            return e.equalValue(other, wit);
        }

        // Whether d has the entries of t at the positions from from on that
        // node, at shift, stands for. Where other, the node of d there, is the
        // same object, both have the same entries.
        fn hasNode(d: *const Value, t: *const Tree, node: ?*const At, other: ?*const At, shift: Shift, from: usize, wit: *common.Eq) bool {
            if (node == other) return true;
            for (0..width) |k| {
                const pos = from + (k << shift);
                if (pos >= t.next) break;
                const x = if (node) |n| n.child[k] else null;
                const y = if (other) |n| n.child[k] else null;
                if (x == y) continue;
                if (shift > 0) {
                    if (!hasNode(d, t, @ptrCast(@alignCast(x)), @ptrCast(@alignCast(y)), shift - bits, pos, wit))
                        return false;
                    continue;
                }
                const changed: ?*const Changed = @ptrCast(@alignCast(x));
                const e = if (changed) |c| &c.entry else e: {
                    // d has a change here. Past its table, t can have no entry
                    if (pos >= t.baseLen()) continue;
                    break :e &t.base.entries()[pos];
                };
                if (!e.isDeleted() and !hasEntry(d, e, true, wit)) return false;
            }
            return true;
        }

        // Whether b has every entry of a
        pub fn isPart(a: *const Value, b: *const Value, wit: *common.Eq) bool {
            if (a.numelements == 0 or a.table == b.table) return true;
            if (b.numelements == 0) return false;
            const hashed = hasHashes(a) and hasHashes(b) and sameHashing(a.hashwit, b.hashwit);
            if (hashed) {
                // Values that come from one share its table and most of the
                // changes
                var t: Tree = .open(a);
                var u: Tree = .open(b);
                if (t.base == u.base) {
                    t.raise(u.shift);
                    u.raise(t.shift);
                    return hasNode(b, &t, t.at, u.at, t.rootShift(), 0, wit);
                }
            }
            var it = iterate(a);
            while (it.next()) |e| {
                if (!hasEntry(b, e, hashed, wit)) return false;
            }
            return true;
        }
    };
}
