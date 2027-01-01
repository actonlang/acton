// The hash table of dict and idict.
//
// A table is one object: a header, an array of indices of size buckets and an
// array of entries. The entries lie in the order in which they were added.
// The hash of a key leads to a bucket, which holds the index of the entry. A
// table of init_size buckets is searched from its first entry on instead, and
// its indices and the hashes in its entries are not read.
//
// This file exports nothing. constant and the functions it calls run at
// compile time, where a table becomes a constant of the program.

const std = @import("std");
const common = @import("common.zig");
const wbar = @import("../rts/wbar.zig");

const Word = common.Word;
const Eq = common.Eq;
const Hashable = common.Hashable;

pub const init_size = 4;
// An index of no entry, where a search ends, and of one that was deleted,
// where it goes on
const empty: c_int = -1;
const dummy: c_int = -2;
const perturb_shift = 5;

// struct $TableG_class in class_hierarchy.h: the class of the tables of size
// buckets
pub const TableClass = extern struct {
    name: [*:0]const u8,
    descriptor: usize,
    size: u64,

    pub const c_name = "struct $TableG_class";
    pub const c_fields = .{ .name = "$name", .descriptor = "$GCdescr" };
};

// The value of a deleted entry, or its key if it has no value
const deleted: Word = @ptrFromInt(1);

// The entry of a dict or an idict
pub const KeyValue = extern struct {
    key: Word,
    value: Word,
    hash: u64,

    pub const none: KeyValue = .{ .key = null, .value = deleted, .hash = 0 };
    const classes = &c.B_dict_tableG_classes;

    pub inline fn isDeleted(e: *const KeyValue) bool {
        return e.value == deleted;
    }

    // Whether e and other have the same object as value
    pub inline fn sameValue(e: *const KeyValue, other: *const KeyValue) bool {
        return e.value == other.value;
    }

    // What equalValue compares two values with
    pub const ValueEq = *Eq;

    pub inline fn equalValue(e: *const KeyValue, other: *const KeyValue, wit: ValueEq) bool {
        return e.sameValue(other) or !wit.ne(e.value, other.value);
    }
};

// Mutable ordered dictionaries with the canonical integer witness only.
// The GC descriptor of this entry marks just value. No integer is reserved.
pub const IntEntry = extern struct {
    key: i64,
    value: Word,

    pub const none: IntEntry = .{ .key = 0, .value = deleted };
    const classes = &int_classes;

    pub inline fn isDeleted(e: *const IntEntry) bool {
        return e.value == deleted;
    }
};
pub var int_classes: [64]TableClass = Table(IntEntry).classes("dict i64 table");

// struct acton_gc_entries in rts/common.h
const GcEntries = extern struct {
    stride: usize,
    per: usize,
    bm: usize,

    pub const c_name = "struct acton_gc_entries";
};

// An entry of the mark stack of the collector
pub const MarkEntry = common.Opaque("struct GC_ms_entry");
// GC_mark_proc of the collector: marks what env says of the object at addr
const MarkProc = fn (addr: *usize, top: *MarkEntry, limit: *MarkEntry, env: usize) callconv(.c) *MarkEntry;

// What this file uses of C
pub const c = struct {
    pub extern var B_dict_tableG_classes: [64]TableClass;

    pub extern fn B_hash(wit: *Hashable, key: Word) u64;
    pub extern fn acton_gc_scan_descriptor(scan: *const MarkProc) usize;
    pub extern fn acton_gc_scan_entries(addr: *anyopaque, descriptor: usize, entries: *anyopaque, env: usize, n: usize, e: *const GcEntries, top: *MarkEntry, limit: *MarkEntry) *MarkEntry;
};

// The body of the scan function of a table t, which marks n entries of type
// Entry, from entries on, as env says
pub inline fn scanEntries(comptime Entry: type, t: *anyopaque, class: *const TableClass, entries: [*]Entry, env: usize, n: usize, top: *MarkEntry, limit: *MarkEntry) *MarkEntry {
    const stride = @sizeOf(Entry) / 8;
    const per = common.descriptor_words / stride;
    const layout = struct {
        const gc_entries: GcEntries = .{ .stride = stride, .per = per, .bm = common.descriptor([per]Entry) };
    };
    return c.acton_gc_scan_entries(t, class.descriptor, entries, env, n, &layout.gc_entries, top, limit);
}

// The classes of the tables of 2^i buckets of a type, whose tables are
// Layout(size) and have at least min_size buckets, with the bitmap descriptors
// of those that one covers
pub fn tableClasses(comptime name: [*:0]const u8, comptime min_size: usize, comptime Layout: fn (comptime usize) type) [64]TableClass {
    var res: [64]TableClass = undefined;
    for (&res, 0..) |*class, i| class.* = .{ .name = name, .descriptor = 0, .size = 1 << i };
    var size = min_size;
    while (@sizeOf(Layout(size)) / 8 <= common.descriptor_words) : (size *= 2)
        res[@ctz(size)].descriptor = common.descriptor(Layout(size));
    return res;
}

// Give the classes of the tables of type T without a bitmap descriptor its
// scan function. Called once, before the first table is made.
pub fn registerScan(comptime T: type, classes: *[64]TableClass) void {
    const descriptor = c.acton_gc_scan_descriptor(@ptrCast(&T.scan));
    for (classes) |*class| {
        if (class.descriptor == 0) class.descriptor = descriptor;
    }
}

// The most entries of a table of size buckets
pub fn capacity(size: usize) usize {
    return 2 * size / 3;
}

// The number of buckets, at least size, for a load of at most minimum
pub fn bucketCount(minimum: usize, size: usize) usize {
    var n = size;
    while (n < minimum) {
        if (n > std.math.maxInt(i64) / 2) common.raiseNoMemory();
        n *= 2;
    }
    return n;
}

// The number of buckets of a table for n entries, and at least size
pub fn sizeFor(n: usize, size: usize) usize {
    return bucketCount((n * 3 + 1) / 2, size);
}

// The buckets of a table in the order in which a hash is searched
const Buckets = struct {
    mask: u64,
    perturb: u64,
    at: u64,

    inline fn of(hash: u64, size: usize) Buckets {
        return .{ .mask = size - 1, .perturb = hash, .at = hash & (size - 1) };
    }

    inline fn next(b: *Buckets) void {
        b.perturb >>= perturb_shift;
        b.at = (b.at *% 5 +% b.perturb +% 1) & b.mask;
    }
};

// Set the indices of entries, none of which is deleted, in the size buckets at
// indices, which are empty
fn setIndices(Entry: type, indices: [*]c_int, size: usize, entries: []const Entry) void {
    for (entries, 0..) |*e, ix| {
        var b: Buckets = .of(if (Entry == IntEntry) intHash(e.key) else e.hash, size);
        while (indices[b.at] != empty) b.next();
        indices[b.at] = @intCast(ix);
    }
}

// Incoming and stored integers must give the same probe sequence.
pub const intHash = @import("hasher.zig").intHash;

pub inline fn hashOf(wit: *Hashable, key: anytype) u64 {
    if (@TypeOf(key) == i64) return intHash(key);
    return c.B_hash(wit, key);
}

// Whether a and b hash and compare keys alike. Two witnesses of one class do if
// they hold no other witnesses.
pub fn sameHashing(a: *Hashable, b: *Hashable) bool {
    return a == b or (a.class == b.class and a.class.class.descriptor == common.no_pointers);
}

// struct $table_struct, declared in dict.h
pub fn Table(comptime Entry: type) type {
    return extern struct {
        class: *const TableClass,
        // The number of buckets, a power of two
        size: i64,
        // The number of entries that can be added
        usable: i64,
        // The number of entries, deleted ones included
        nentries: i64,

        const Self = @This();

        pub const Head = Map(Entry);

        // A table of size buckets as one struct
        fn Layout(comptime size: usize) type {
            return extern struct {
                head: Self,
                indices: [size]c_int,
                entries: [capacity(size)]Entry,
            };
        }

        pub inline fn indices(t: *const Self) [*]c_int {
            return @ptrCast(@constCast(@as([*]const Self, @ptrCast(t)) + 1));
        }

        pub inline fn entries(t: *const Self) [*]Entry {
            return @ptrCast(@alignCast(t.indices() + @as(usize, @intCast(t.size))));
        }

        // The classes of the tables of 2^i buckets, to be exported by the
        // file of a type. The collector marks the pointers of every entry of a
        // small table by the bitmap descriptor of its class, and those of the
        // entries that a larger table counts in nentries by a mark procedure,
        // which calls scan. The entries after those hold no pointer.
        pub fn classes(comptime name: [*:0]const u8) [64]TableClass {
            return tableClasses(name, init_size, Layout);
        }

        pub fn scan(t: *Self, top: *MarkEntry, limit: *MarkEntry, env: usize) callconv(.c) *MarkEntry {
            return scanEntries(Entry, t, t.class, t.entries(), env, @intCast(t.nentries), top, limit);
        }

        // A table of size buckets, a power of two of at least init_size, with
        // its counts and indices still to fill
        fn new(size: usize) *Self {
            const n = capacity(size);
            if (n > std.math.maxInt(c_int)) common.raiseNoMemory();
            const bytes = @sizeOf(Self) + size * @sizeOf(c_int) + n * @sizeOf(Entry);
            const t: *Self = @ptrCast(@alignCast(common.make(.class, &Entry.classes[@ctz(size)], bytes)));
            t.size = @intCast(size);
            return t;
        }

        // A table of size buckets without entries
        pub fn init(size: usize) *Self {
            const t = new(size);
            t.usable = @intCast(capacity(size));
            t.nentries = 0;
            @memset(t.indices()[0..size], empty);
            return t;
        }

        // A table of the same size with the same contents
        pub fn copy(from: *const Self) *Self {
            const t = new(@intCast(from.size));
            t.usable = from.usable;
            t.nentries = from.nentries;
            const size: usize = @intCast(from.size);
            @memcpy(t.indices()[0..size], from.indices()[0..size]);
            const n: usize = @intCast(from.nentries);
            @memcpy(t.entries()[0..n], from.entries()[0..n]);
            return t;
        }

        // A table of size buckets with the entries of d in the same order,
        // without the deleted ones
        pub fn rebuilt(d: *const Head, size: usize) *Self {
            const t = init(size);
            // Read after the allocation, which can collect: a register that
            // held the old table across it could leave a copy in a frame of
            // the collector, which would keep the old table alive at a later
            // collection
            const old = d.table;
            const n: usize = @intCast(d.numelements);
            if (n == 0) return t;
            t.usable -= d.numelements;
            t.nentries = d.numelements;
            const to = t.entries()[0..n];
            var from = old.?.entries();
            if (old.?.nentries == d.numelements) {
                @memcpy(to, from[0..n]);
            } else {
                for (to) |*e| {
                    while (from[0].isDeleted()) from += 1;
                    e.* = from[0];
                    from += 1;
                }
            }
            if (size > init_size) {
                if (Entry != IntEntry and old.?.size == init_size) {
                    for (to) |*e| e.hash = hashOf(d.hashwit, e.key);
                }
                setIndices(Entry, t.indices(), size, to);
            }
            return t;
        }

        // The hash that a search of t for key needs
        pub inline fn hashFor(t: *const Self, wit: *Hashable, key: @FieldType(Entry, "key")) u64 {
            return if (t.size > init_size) hashOf(wit, key) else 0;
        }

        // Where a search ended: at entry ix, or at null. bucket is that of
        // the entry, or if inserting is set, the one for a new entry with the
        // key.
        pub const Found = struct {
            entry: ?*Entry,
            ix: usize = undefined,
            bucket: usize,
        };

        pub inline fn search(t: *const Self, wit: *Hashable, hash: u64, key: @FieldType(Entry, "key"), comptime inserting: bool) Found {
            if (t.size == init_size) {
                for (t.entries()[0..@intCast(t.nentries)], 0..) |*e, ix| {
                    if (!e.isDeleted() and (if (Entry == IntEntry) e.key == key else (e.key == key or wit.eq(key, e.key))))
                        return .{ .entry = e, .ix = ix, .bucket = undefined };
                }
                return .{ .entry = null, .bucket = @intCast(t.nentries) };
            }
            var b: Buckets = .of(hash, @intCast(t.size));
            // The first bucket without an entry on the way, or no_bucket
            const no_bucket = std.math.maxInt(usize);
            var free: usize = no_bucket;
            while (true) : (b.next()) {
                const ix = t.indices()[b.at];
                if (ix == empty)
                    return .{ .entry = null, .bucket = if (free == no_bucket) b.at else free };
                if (ix >= 0) {
                    const e = &t.entries()[@intCast(ix)];
                    if (!e.isDeleted() and (if (Entry == IntEntry) e.key == key else (e.key == key or (e.hash == hash and wit.eq(key, e.key)))))
                        return .{ .entry = e, .ix = @intCast(ix), .bucket = b.at };
                } else if (inserting and free == no_bucket) {
                    // An entry with the key can still follow
                    free = b.at;
                }
            }
        }

        // The entry with key. hash is not read in a table of init_size
        // buckets.
        pub inline fn find(t: *const Self, wit: *Hashable, hash: u64, key: @FieldType(Entry, "key")) ?*Entry {
            return t.search(wit, hash, key, false).entry;
        }

        // The index of e, an entry of t
        pub inline fn indexOf(t: *const Self, e: *const Entry) usize {
            return e - t.entries();
        }

        // The bucket for a new entry with a key that t does not have
        pub fn freeBucket(t: *const Self, hash: u64) usize {
            if (t.size == init_size) return @intCast(t.nentries);
            var b: Buckets = .of(hash, @intCast(t.size));
            while (t.indices()[b.at] >= 0) b.next();
            return b.at;
        }

        // Add e, for which t has room, at the end. The bucket is one that
        // search or freeBucket gave.
        pub inline fn append(t: *Self, bucket: usize, e: Entry) void {
            const n: usize = @intCast(t.nentries);
            const to = &t.entries()[n];
            t.indices()[bucket] = @intCast(n);
            inline for (comptime std.meta.fieldNames(Entry)) |name| {
                const v = @field(e, name);
                if (@TypeOf(v) == Word)
                    wbar.store(&@field(to, name), v)
                else
                    @field(to, name) = v;
            }
            t.usable -= 1;
            t.nentries += 1;
        }

        // Let the searches of a table of more than init_size buckets go past
        // the bucket
        pub inline fn clearBucket(t: *Self, bucket: usize) void {
            t.indices()[bucket] = dummy;
        }

        // The bucket of entry ix, which has hash
        pub fn bucketOf(t: *const Self, hash: u64, ix: usize) usize {
            var b: Buckets = .of(hash, @intCast(t.size));
            while (t.indices()[b.at] != ix) b.next();
            return b.at;
        }

        // A table of the entries, whose keys differ and which hold the hashes
        // of their keys, as a constant
        pub fn constant(comptime from: []const Entry) *const Self {
            const size = sizeFor(from.len, init_size);
            @setEvalBranchQuota(1000 + 100 * size);
            var t: Layout(size) = .{
                .head = .{
                    .class = &Entry.classes[@ctz(size)],
                    .size = size,
                    .usable = capacity(size) - from.len,
                    .nentries = from.len,
                },
                .indices = @splat(empty),
                .entries = undefined,
            };
            for (&t.entries, 0..) |*e, i|
                e.* = if (i < from.len) from[i] else std.mem.zeroes(Entry);
            if (size > init_size) setIndices(Entry, &t.indices, size, from);
            const done = t;
            return &done.head;
        }
    };
}

// The class of a Tree of hash_tree.zig, which a value with changes has as
// table. The pointers of every Tree are base, at and index, its first fields.
pub const tree_class: TableClass = .{
    .name = "tree of changes",
    .descriptor = common.descriptor(extern struct { class: *const TableClass, pointers: [3]Word }),
    .size = 0,
};

// The fields of struct B_dict and struct B_idict after the class. An idict
// with changes has a Tree as table, which the class of the table tells apart.
pub fn Map(comptime Entry_: type) type {
    return extern struct {
        // How to hash and compare the keys, set by the constructor
        hashwit: *Hashable,
        table: ?*Table(Entry) = null,
        // The number of entries without the deleted ones
        numelements: i64 = 0,

        const Self = @This();
        pub const Entry = Entry_;

        pub inline fn len(d: *const Self) usize {
            return @intCast(d.numelements);
        }

        // The entries, deleted ones included, of a flat value
        pub inline fn entries(d: *const Self) []Entry {
            const t = d.table orelse return &.{};
            return t.entries()[0..@intCast(t.nentries)];
        }

        // The entry with key, of a flat value
        pub inline fn lookup(d: *const Self, key: @FieldType(Entry, "key")) ?*Entry {
            const t = d.table orelse return null;
            return t.find(d.hashwit, t.hashFor(d.hashwit, key), key);
        }

        // The rest is for hash_tree.zig ///////////////////////////////////////

        // The first position that can have an entry
        pub const first = 0;
        // Whether many positions have none
        pub const sparse = false;

        pub inline fn isChanged(d: *const Self) bool {
            const t = d.table orelse return false;
            return t.class == &tree_class;
        }

        // Whether the entries hold the hashes of their keys, which the entries
        // of a table of init_size buckets may not
        pub inline fn hasHashes(d: *const Self) bool {
            const t = d.table orelse return false;
            return d.isChanged() or t.size != init_size;
        }

        // The entry with key, of a flat value. hash is not read if the entries
        // hold none.
        pub inline fn find(d: *const Self, hash: u64, key: Word) ?*Entry {
            const t = d.table orelse return null;
            return t.find(d.hashwit, hash, key);
        }

        // The value of n entries in tree
        pub fn ofChanges(hashwit: *Hashable, n: usize, tree: *const anyopaque) Self {
            return .{ .hashwit = hashwit, .table = @ptrCast(@alignCast(@constCast(tree))), .numelements = @intCast(n) };
        }

        // An empty value with room for n entries
        pub fn sized(hashwit: *Hashable, n: usize) Self {
            return .{ .hashwit = hashwit, .table = .init(sizeFor(n, init_size)) };
        }

        // Add an entry with its hash and with a key that d does not have, for
        // which d has room
        pub inline fn addNew(d: *Self, e: Entry) void {
            const t = d.table.?;
            t.append(t.freeBucket(e.hash), e);
            d.numelements += 1;
        }

        // A copy of a flat value in a table of its own, with room for more
        pub fn copied(d: *const Self, room: usize) Self {
            var res = d.*;
            res.table = .rebuilt(d, sizeFor(d.len() + room, init_size));
            return res;
        }

        pub fn constant(comptime hashwit: *Hashable, comptime from: []const Entry) Self {
            return .{
                .hashwit = hashwit,
                .table = if (from.len > 0) @constCast(Table(Entry).constant(from)) else null,
                .numelements = from.len,
            };
        }

        // The table that a tree has the changes of
        pub const Base = extern struct {
            table: *const Table(Entry),

            pub inline fn of(d: *const Self) Base {
                return .{ .table = d.table.? };
            }

            // The number of positions
            pub inline fn len(b: Base) usize {
                return @intCast(b.table.nentries);
            }

            // A value of n entries can have a part of this number as changes
            pub inline fn countFor(b: Base, _: usize) usize {
                return b.len();
            }

            pub inline fn entries(b: Base) [*]Entry {
                return b.table.entries();
            }

            // The entry with key, and its position in pos
            pub inline fn find(b: Base, hashwit: *Hashable, hash: u64, key: Word, pos: *usize) ?*Entry {
                const found = b.table.search(hashwit, hash, key, false);
                const e = found.entry orelse return null;
                pos.* = found.ix;
                return e;
            }
        };

        // A flat value that is being built. d has its entries, in a table that
        // no other value holds if own is set.
        pub const Draft = struct {
            d: Self,
            own: bool = true,

            pub fn empty(hashwit: *Hashable) Draft {
                return .{ .d = .{ .hashwit = hashwit } };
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
                w.d.table = .rebuilt(&w.d, sizeFor(w.d.len() + room, init_size));
                w.own = true;
            }

            fn hashFor(w: *const Draft, e: *const Entry, hashed: bool) u64 {
                const t = w.d.table orelse return 0;
                if (t.size == init_size) return 0;
                return if (hashed) e.hash else hashOf(w.d.hashwit, e.key);
            }

            // The entry with the key of e. hashed tells whether e holds the
            // hash that w has for the key.
            pub fn find(w: *const Draft, e: *const Entry, hashed: bool) ?*Entry {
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
            pub fn append(w: *Draft, e: *const Entry, hashed: bool, room: usize) void {
                if (!w.own or w.d.table == null or w.d.table.?.usable == 0)
                    w.takeTable(@max(room, 1));
                var entry = e.*;
                entry.hash = w.hashFor(e, hashed);
                w.d.addNew(entry);
            }

            // Give old, an entry of w, the value of e
            pub fn replace(w: *Draft, old: *Entry, e: *const Entry) void {
                if (old.sameValue(e)) return;
                w.ownEntry(old).value = e.value;
            }

            // Delete old, an entry of w
            pub fn delete(w: *Draft, old: *Entry) void {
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
                    old.value = e.value;
                    return;
                }
                // A table that grows from init_size buckets needs the hash
                const hashed = w.d.table != null and w.d.table.?.size > init_size;
                w.append(&e, hashed, room);
            }

            // Give w a smaller table if deletions have left many places in it
            pub fn trim(w: *Draft) void {
                const n = w.d.len();
                const t = w.d.table orelse return;
                const size = sizeFor(n, init_size);
                if (n == 0)
                    w.d.table = null
                else if (2 * n < t.nentries or 4 * size <= t.size)
                    w.d.table = .rebuilt(&w.d, size);
            }
        };
    };
}

// The hash of a str or an int at compile time, as their Hashable witnesses
// hash them
pub fn constantHash(comptime key: anytype) u64 {
    @setEvalBranchQuota(100_000);
    return std.hash.Wyhash.hash(0, switch (@TypeOf(key.*)) {
        common.Str => key.bytes.?[0..@intCast(key.nbytes)],
        common.Int => std.mem.asBytes(&key.val),
        else => |T| @compileError("no constant hash of " ++ @typeName(T)),
    });
}
