// The builtin flatdict: a mapping without an order, in one table that is
// searched with open addressing and whose buckets hold the entries themselves.
//
// A key lies in the first bucket that was free from the bucket of its hash on,
// so a search ends at an empty bucket. A deletion moves entries back into the
// bucket it empties instead of marking it.
//
// flatdict.h is what C sees of it: the struct, the length that generated C
// inlines and the declarations of what this file exports. ../c_checks.zig
// checks them against the Zig code.
//
// A raise longjmps out of the Zig frames that called it. Zig knows nothing of
// that, so no defer or errdefer may wait in a function that can raise.

const std = @import("std");
const common = @import("common.zig");
const dict = @import("dict.zig");
const hash_table = @import("hash_table.zig");
const int = @import("int.zig");
const registration = @import("registration.zig");
const serialize = @import("serialize.zig");
const wbar = @import("../rts/wbar.zig");

const Word = common.Word;
const Class = common.Class;
const Str = common.Str;
const Show = common.Show;
const Hashable = common.Hashable;
const Iterable = common.Iterable;
const Iterator = common.Iterator;
const Tuple = common.Tuple;
const List = common.List;
const State = common.State;
const Row = common.Row;
const NoneType = common.Opaque("struct B_NoneType");
const TableClass = hash_table.TableClass;
const capacity = hash_table.capacity;
const hashOf = hash_table.hashOf;

const serial_id = registration.id("FLATDICT_ID");
const iterator_serial_id = registration.id("FLATDICTITERATOR_ID");

pub const c_values = .{
    .{ "ACTON_GC_KIND(struct B_flatdict, B_flatdictG_GCFIELDS)", @backingInt(common.kindOf(Flatdict)) },
};

// The entry in a bucket. The value of an empty bucket is one that no value
// has, as a key and a value can both be None, and its key is null.
const Entry = extern struct {
    hash: u64,
    key: Word,
    value: Word,

    const empty: Word = @ptrFromInt(1);

    inline fn isEmpty(e: *const Entry) bool {
        return e.value == empty;
    }
};

const min_size = 4;
const max_size = (std.math.maxInt(usize) - @sizeOf(Table)) / @sizeOf(Entry);

// struct B_flatdict_table in flatdict.h, whose size buckets follow it
const Table = extern struct {
    class: *const TableClass,
    // The number of buckets that reserve asked for, which deletions keep, or 0
    reserved: usize,
    // The number of buckets, a power of two
    size: usize,

    // A table of size buckets as one struct
    fn Layout(comptime size: usize) type {
        return extern struct {
            head: Table,
            buckets: [size]Entry,
        };
    }

    // The classes of the tables of 2^i buckets. The collector marks the keys
    // and values of a small table by the bitmap descriptor of its class, and
    // those of a larger one by a mark procedure, which calls scan.
    var classes: [64]TableClass = hash_table.tableClasses("flatdict table", min_size, Layout);

    pub fn scan(t: *Table, top: *hash_table.MarkEntry, limit: *hash_table.MarkEntry, env: usize) callconv(.c) *hash_table.MarkEntry {
        return hash_table.scanEntries(Entry, t, t.class, t.buckets(), env, t.size, top, limit);
    }

    // B_flatdict_register_tables, which $register_builtin calls
    fn registerAll() callconv(.c) void {
        hash_table.registerScan(Table, &classes);
    }

    // A table of size buckets, all empty
    fn init(size: usize, reserved: usize) *Table {
        const bytes = @sizeOf(Table) + size * @sizeOf(Entry);
        const t: *Table = @ptrCast(@alignCast(common.make(.class, &classes[@ctz(size)], bytes)));
        t.size = size;
        t.reserved = reserved;
        // The table is cleared, which leaves the values to set
        for (t.buckets()[0..t.size]) |*e| e.value = Entry.empty;
        return t;
    }

    inline fn buckets(t: *const Table) [*]Entry {
        return @ptrCast(@constCast(@as([*]const Table, @ptrCast(t)) + 1));
    }

    // The bucket for a new entry of hash, whose key t does not have
    fn freeBucket(t: *const Table, hash: u64) usize {
        const mask = t.size - 1;
        var at = hash & mask;
        while (!t.buckets()[at].isEmpty()) at = (at + 1) & mask;
        return at;
    }

    // The number of buckets for n entries
    fn sizeFor(n: u64) usize {
        var size: usize = min_size;
        while (n > capacity(size)) {
            if (size > max_size / 2) common.raise(&c.B_MemoryErrorG_methods, "flatdict allocation failed");
            size *= 2;
        }
        return size;
    }

    fn isSize(n: usize) bool {
        return n >= min_size and n <= max_size and n & (n - 1) == 0;
    }
};

// struct B_flatdict in flatdict.h
pub const Flatdict = extern struct {
    class: *Class,
    hashwit: *Hashable,
    table: ?*Table,
    numelements: usize,

    pub const c_name = "struct B_flatdict";

    fn new(hashwit: *Hashable, wit: ?*Iterable, iterable: Word) callconv(.c) *Flatdict {
        const d = cleared();
        _ = d.__init__(hashwit, wit, iterable);
        return d;
    }

    fn cleared() *Flatdict {
        return common.cleared(Flatdict, comptime common.kindOf(Flatdict), &c.B_flatdictG_methods);
    }

    pub fn __init__(d: *Flatdict, hashwit: *Hashable, wit: ?*Iterable, iterable: Word) callconv(.c) ?*NoneType {
        wbar.store(&d.hashwit, hashwit);
        d.numelements = 0;
        d.table = null;
        d.update(wit, iterable);
        return null;
    }

    pub fn reserve(d: *Flatdict, n: i64) callconv(.c) ?*NoneType {
        if (n < 0) common.raise(&c.B_ValueErrorG_methods, "flatdict.reserve requires a nonnegative entry count");
        if (n == 0) return null;
        const size = Table.sizeFor(@intCast(n));
        if (d.table) |t| {
            if (t.size >= size) {
                t.reserved = @max(t.reserved, size);
                return null;
            }
        }
        _ = d.rebuild(size, size);
        return null;
    }

    // Give d a table of size buckets with its entries
    fn rebuild(d: *Flatdict, size: usize, reserved: usize) *Table {
        const t: *Table = .init(size, reserved);
        // Read after the allocation, as in rebuilt in hash_table.zig
        if (d.table) |old| {
            for (old.buckets()[0..old.size]) |*e| {
                if (!e.isEmpty()) t.buckets()[t.freeBucket(e.hash)] = e.*;
            }
        }
        wbar.store(&d.table, t);
        return t;
    }

    // Give d a table with room for about twice its entries, or for those that
    // it reserves
    fn resize(d: *Flatdict) *Table {
        const reserved = if (d.table) |t| t.reserved else 0;
        return d.rebuild(@max(reserved, Table.sizeFor(2 * d.numelements)), reserved);
    }

    // Where a search ended: at an entry, or at the empty bucket for the key,
    // which is undefined if d has no table
    const Found = struct {
        entry: ?*Entry,
        bucket: usize,
    };

    inline fn search(d: *const Flatdict, hash: u64, key: Word) Found {
        const t = d.table orelse return .{ .entry = null, .bucket = undefined };
        const wit = d.hashwit;
        const mask = t.size - 1;
        var at = hash & mask;
        while (true) : (at = (at + 1) & mask) {
            const e = &t.buckets()[at];
            if (e.isEmpty()) return .{ .entry = null, .bucket = at };
            if (e.hash == hash and (e.key == key or wit.eq(key, e.key))) return .{ .entry = e, .bucket = at };
        }
    }

    inline fn find(d: *const Flatdict, key: Word) ?*Entry {
        if (d.table == null) return null;
        return d.search(hashOf(d.hashwit, key), key).entry;
    }

    // Add an entry with a key that d does not have, a search for which ended
    // at bucket
    fn insert(d: *Flatdict, bucket: usize, hash: u64, key: Word, value: Word) void {
        var t = d.table;
        var at = bucket;
        if (t == null or d.numelements >= capacity(t.?.size)) {
            t = d.resize();
            at = t.?.freeBucket(hash);
        }
        const e = &t.?.buckets()[at];
        e.hash = hash;
        wbar.store(&e.key, key);
        wbar.store(&e.value, value);
        d.numelements += 1;
    }

    // Empty a bucket. Each entry after it that a search would no longer reach
    // moves back into the empty one, which leaves its own bucket empty.
    fn delete(d: *Flatdict, bucket: usize) void {
        const t = d.table.?;
        const buckets = t.buckets();
        const mask = t.size - 1;
        var hole = bucket;
        var at = (hole + 1) & mask;
        while (!buckets[at].isEmpty()) : (at = (at + 1) & mask) {
            // The distances from the first bucket that a search for the entry
            // looks at
            const home = buckets[at].hash & mask;
            if ((hole -% home) & mask < (at -% home) & mask) {
                wbar.range(&buckets[hole], @sizeOf(Entry));
                buckets[hole] = buckets[at];
                hole = at;
            }
        }
        buckets[hole].key = null;
        buckets[hole].value = Entry.empty;
        d.numelements -= 1;
        if (t.size > min_size and 10 * d.numelements < t.size and t.size > t.reserved) _ = d.resize();
    }

    // What generated code calls for a flatdict without a witness

    pub inline fn len(d: *const Flatdict) i64 {
        return @intCast(d.numelements);
    }

    fn get(d: *Flatdict, key: Word, default: Word) callconv(.c) Word {
        return (d.find(key) orelse return default).value;
    }

    fn setitem(d: *Flatdict, key: Word, value: Word) callconv(.c) ?*NoneType {
        const hash = hashOf(d.hashwit, key);
        const found = d.search(hash, key);
        if (found.entry) |e| wbar.store(&e.value, value) else d.insert(found.bucket, hash, key, value);
        return null;
    }

    fn delitem(d: *Flatdict, key: Word) callconv(.c) ?*NoneType {
        _ = d.pop(key, null);
        return null;
    }

    // What the witnesses call

    fn getitem(d: *Flatdict, key: Word, show_key: *Show) Word {
        return (d.find(key) orelse c.B_KeyError_raise(show_key, key, @constCast(&key_message))).value;
    }

    // A constant message, so that a raise allocates none
    const key_message = common.staticStr("getitem: key not in flatdict");

    inline fn pop(d: *Flatdict, key: Word, default: Word) Word {
        if (d.numelements == 0) return default;
        const found = d.search(hashOf(d.hashwit, key), key);
        const value = (found.entry orelse return default).value;
        d.delete(found.bucket);
        return value;
    }

    // The last entry of the table, or null if d is empty
    fn popitem(d: *Flatdict) ?*Tuple {
        if (d.numelements == 0) return null;
        const t = d.table.?;
        const buckets = t.buckets();
        var at = t.size - 1;
        while (buckets[at].isEmpty()) at -= 1;
        const item = Tuple.pair(buckets[at].key, buckets[at].value);
        d.delete(at);
        return item;
    }

    fn setdefault(d: *Flatdict, key: Word, default: Word) Word {
        const hash = hashOf(d.hashwit, key);
        const found = d.search(hash, key);
        if (found.entry) |e| return e.value;
        d.insert(found.bucket, hash, key, default);
        return default;
    }

    fn update(d: *Flatdict, wit: ?*Iterable, iterable: Word) void {
        const it = (wit orelse return).iter(iterable orelse return);
        while (it.next()) |item| {
            const pair = @as(*Tuple, @ptrCast(@alignCast(item.?))).components();
            _ = d.setitem(pair[0], pair[1]);
        }
    }

    // "flatdict({key:value, ...})"
    fn text(d: *Flatdict, keys: *Show, values: *Show) *Str {
        const parts = c.B_listD_new(d.len());
        if (d.table) |t| {
            for (t.buckets()[0..t.size]) |*e| {
                if (!e.isEmpty()) _ = c.B_list_base_append(@ptrCast(parts), dict.pairText(e.key, e.value, keys, values));
            }
        }
        return c.@"$FORMAT_len"("flatdict(%s)", 12, c.B_strD_join_par('{', parts, '}'));
    }

    // FLATDICT_ID is above ITEM_ID, so the generic serializer has written the
    // header of the object. A row holds the counts, and then come the entries
    // in the order of their buckets, a None for each empty one, so that a
    // restored iterator goes on in the same place.
    pub fn __serialize__(d: *Flatdict, state: *State) callconv(.c) void {
        const row = c.@"$add_header"(serial_id, 3, state);
        const blob: [*]usize = @ptrCast(row.blob());
        blob[0] = d.numelements;
        blob[1] = if (d.table) |t| t.size else 0;
        blob[2] = if (d.table) |t| t.reserved else 0;
        common.stepSerialize(d.hashwit, state);
        const t = d.table orelse return;
        for (t.buckets()[0..t.size]) |*e| {
            if (e.isEmpty()) {
                common.stepSerialize(null, state);
                continue;
            }
            common.stepSerialize(int.boxed(e.hash), state);
            common.stepSerialize(e.key, state);
            common.stepSerialize(e.value, state);
        }
    }

    pub fn __deserialize__(restored: ?*Flatdict, state: *State) callconv(.c) *Flatdict {
        const row = rowOf(serial_id, 3, state);
        const blob: [*]const usize = @ptrCast(row.blob());
        const count = blob[0];
        const size = blob[1];
        const reserved = blob[2];
        if ((size != 0 and !Table.isSize(size)) or (reserved != 0 and !Table.isSize(reserved)) or
            reserved > size or count > capacity(size)) invalid();

        const d = restored orelse d: {
            const d = cleared();
            serialize.register(d, state);
            break :d d;
        };
        _ = state.takeRow();
        wbar.store(&d.hashwit, @ptrCast(@alignCast(common.stepDeserialize(state).?)));
        const table: ?*Table = if (size > 0) .init(size, reserved) else null;
        var live: usize = 0;
        if (table) |t| {
            for (t.buckets()[0..t.size]) |*e| {
                e.hash = int.value(u64, common.stepDeserialize(state) orelse continue);
                wbar.store(&e.key, common.stepDeserialize(state));
                wbar.store(&e.value, common.stepDeserialize(state));
                live += 1;
            }
        }
        if (live != count) invalid();
        d.numelements = count;
        wbar.store(&d.table, table);
        return d;
    }
};

// The next row, which must be of class id with a blob of blob_size words
fn rowOf(id: c_int, blob_size: c_int, state: *State) *Row {
    const row = state.row orelse invalid();
    if (row.class_id != id or row.blob_size != blob_size) invalid();
    return row;
}

fn invalid() noreturn {
    common.raise(&c.B_ValueErrorG_methods, "invalid serialized flatdict");
}

// An iterator of a flatdict, for its keys, values and items alike
const FlatdictIterator = extern struct {
    class: *const Methods = &methods,
    source: *Flatdict,
    // The next bucket
    cursor: usize = 0,
    view: View,

    // What the iterator gives of each entry, by the numbers in its row
    const View = enum(c_uint) { keys, values, items };

    const Methods = common.IteratorClass(FlatdictIterator, Flatdict);

    fn new(d: *Flatdict, view: View) *Iterator {
        return @ptrCast(common.new(FlatdictIterator{ .source = d, .view = view }));
    }

    fn __next__(it: *FlatdictIterator, out: *Word) callconv(.c) bool {
        const t = it.source.table orelse return false;
        while (it.cursor < t.size) {
            const e = &t.buckets()[it.cursor];
            it.cursor += 1;
            if (e.isEmpty()) continue;
            out.* = switch (it.view) {
                .keys => e.key,
                .values => e.value,
                .items => Tuple.pair(e.key, e.value),
            };
            return true;
        }
        return false;
    }

    fn __serialize__(it: *FlatdictIterator, state: *State) callconv(.c) void {
        const row = c.@"$add_header"(iterator_serial_id, 2, state);
        const blob: [*]usize = @ptrCast(row.blob());
        blob[0] = it.cursor;
        blob[1] = @backingInt(it.view);
        common.stepSerialize(it.source, state);
    }

    fn __deserialize__(restored: ?*FlatdictIterator, state: *State) callconv(.c) *FlatdictIterator {
        const row = rowOf(iterator_serial_id, 2, state);
        const blob: [*]const usize = @ptrCast(row.blob());
        if (blob[1] > @backingInt(View.items)) invalid();
        const it = restored orelse it: {
            const it = common.cleared(FlatdictIterator, comptime common.kindOf(FlatdictIterator), &methods);
            serialize.register(it, state);
            break :it it;
        };
        it.cursor = blob[0];
        it.view = @fromBackingInt(@intCast(blob[1]));
        _ = state.takeRow();
        wbar.store(&it.source, @ptrCast(@alignCast(common.stepDeserialize(state).?)));
        return it;
    }

    var methods: Methods = .{
        .class = .{ .name = "B_flatdict_iterator", .descriptor = common.descriptor(FlatdictIterator), .superclass = &c.B_IteratorG_methods },
        .__serialize__ = &__serialize__,
        .__deserialize__ = &__deserialize__,
        .__next__ = &__next__,
    };
};

// struct B_MappingD_flatdict in the generated __builtin__.h
const MappingD_flatdict = extern struct {
    class: *const anyopaque,
    parents: [7]*anyopaque,
    key: *Hashable,
    key_show: *Show,

    pub const c_name = "struct B_MappingD_flatdict";
    pub const c_fields = .{
        .parents = [_][]const u8{
            "W_EqD_AD_Container", "W_EqD_AD_IMapping", "W_ShowD_AD_IMapping", "W_IIndexed",
            "W_EqD_AD_Mapping",   "W_ShowD_AD_Mapping", "W_Indexed",
        },
        .key = "W_HashableD_AD_MappingD_flatdict",
        .key_show = "W_ShowD_AD_MappingD_flatdict",
    };

    pub fn __iter__(_: ?*MappingD_flatdict, d: *Flatdict) callconv(.c) *Iterator {
        return FlatdictIterator.new(d, .keys);
    }

    pub fn __fromiter__(wit: *MappingD_flatdict, iterable_wit: ?*Iterable, iterable: Word) callconv(.c) *Flatdict {
        return Flatdict.new(wit.key, iterable_wit, iterable);
    }

    pub fn __len__(_: ?*MappingD_flatdict, d: *Flatdict) callconv(.c) i64 {
        return d.len();
    }

    pub fn __contains__(_: ?*MappingD_flatdict, d: *Flatdict, key: Word) callconv(.c) bool {
        return d.find(key) != null;
    }

    pub fn __containsnot__(_: ?*MappingD_flatdict, d: *Flatdict, key: Word) callconv(.c) bool {
        return d.find(key) == null;
    }

    pub fn get(_: ?*MappingD_flatdict, d: *Flatdict, key: Word) callconv(.c) Word {
        return d.get(key, null);
    }

    pub fn get_def(_: ?*MappingD_flatdict, d: *Flatdict, key: Word, default: Word) callconv(.c) Word {
        return d.get(key, default);
    }

    pub fn keys(_: ?*MappingD_flatdict, d: *Flatdict) callconv(.c) *Iterator {
        return FlatdictIterator.new(d, .keys);
    }

    pub fn values(_: ?*MappingD_flatdict, d: *Flatdict) callconv(.c) *Iterator {
        return FlatdictIterator.new(d, .values);
    }

    pub fn items(_: ?*MappingD_flatdict, d: *Flatdict) callconv(.c) *Iterator {
        return FlatdictIterator.new(d, .items);
    }

    pub fn pop(_: ?*MappingD_flatdict, d: *Flatdict, key: Word) callconv(.c) Word {
        return d.pop(key, null);
    }

    pub fn pop_def(_: ?*MappingD_flatdict, d: *Flatdict, key: Word, default: Word) callconv(.c) Word {
        return d.pop(key, default);
    }

    pub fn update(_: ?*MappingD_flatdict, d: *Flatdict, wit: ?*Iterable, iterable: Word) callconv(.c) ?*NoneType {
        d.update(wit, iterable);
        return null;
    }

    pub fn popitem(_: ?*MappingD_flatdict, d: *Flatdict) callconv(.c) ?*Tuple {
        return d.popitem();
    }

    pub fn setdefault(_: ?*MappingD_flatdict, d: *Flatdict, key: Word, default: Word) callconv(.c) Word {
        return d.setdefault(key, default);
    }
};

// The start of struct B_IndexedD_MappingD_flatdict
const IndexedD_MappingD_flatdict = extern struct {
    class: *const anyopaque,
    key_eq: *common.Eq,
    key_show: *Show,

    pub const c_start = "struct B_IndexedD_MappingD_flatdict";
    pub const c_fields = .{ .key_eq = "W_EqD_AD_IIndexed", .key_show = "W_ShowD_AD_IIndexed" };

    pub fn __getitem__(wit: *IndexedD_MappingD_flatdict, d: *Flatdict, key: Word) callconv(.c) Word {
        return d.getitem(key, wit.key_show);
    }

    pub fn __setitem__(_: ?*IndexedD_MappingD_flatdict, d: *Flatdict, key: Word, value: Word) callconv(.c) ?*NoneType {
        return d.setitem(key, value);
    }

    pub fn __delitem__(_: ?*IndexedD_MappingD_flatdict, d: *Flatdict, key: Word) callconv(.c) ?*NoneType {
        return d.delitem(key);
    }
};

// The start of struct B_IIndexedD_MappingD_flatdict
const IIndexedD_MappingD_flatdict = extern struct {
    class: *const anyopaque,
    key_eq: *common.Eq,
    key_show: *Show,

    pub const c_start = "struct B_IIndexedD_MappingD_flatdict";
    pub const c_fields = .{ .key_eq = "W_EqD_AD_IIndexed", .key_show = "W_ShowD_AD_IIndexed" };

    pub fn __getitem__(wit: *IIndexedD_MappingD_flatdict, d: *Flatdict, key: Word) callconv(.c) Word {
        return d.getitem(key, wit.key_show);
    }
};

// struct B_ShowD_flatdict in the generated __builtin__.h
const ShowD_flatdict = extern struct {
    class: *const anyopaque,
    hash: *Hashable,
    key: *Show,
    value: *Show,

    pub const c_name = "struct B_ShowD_flatdict";
    pub const c_fields = .{
        .hash = "W_HashableD_AD_ShowD_flatdict",
        .key = "W_ShowD_AD_ShowD_flatdict",
        .value = "W_ShowD_BD_ShowD_flatdict",
    };

    pub fn __str__(wit: *ShowD_flatdict, d: *Flatdict) callconv(.c) *Str {
        return d.text(wit.key, wit.value);
    }

    pub fn __repr__(wit: *ShowD_flatdict, d: *Flatdict) callconv(.c) *Str {
        return d.text(wit.key, wit.value);
    }
};

const BoolD_flatdict = opaque {
    pub const c_name = "struct B_BoolD_flatdict";

    pub fn __bool__(_: ?*BoolD_flatdict, d: *Flatdict) callconv(.c) bool {
        return d.numelements != 0;
    }
};

// What this file uses of C
pub const c = struct {
    pub extern var B_flatdictG_methods: Class;
    pub extern var B_IteratorG_methods: Class;
    pub extern var B_ValueErrorG_methods: Class;
    pub extern var B_MemoryErrorG_methods: Class;

    pub extern fn B_KeyError_raise(show_key: *Show, key: Word, message: ?*Str) noreturn;
    pub extern fn B_listD_new(capacity: i64) *List;
    pub extern fn B_list_base_append(list: *common.Opaque("struct B_list_base"), x: Word) ?*NoneType;
    pub extern fn B_strD_join_par(left: c_char, elems: *List, right: c_char) *Str;
    pub extern fn @"$FORMAT_len"(format: [*:0]const u8, nbytes: i64, ...) *Str;
    pub extern fn @"$add_header"(id: c_int, blob_size: i64, state: *State) *Row;
};

// What this file exports
pub const c_exports = .{
    .{ "B_flatdict_register_tables", &Table.registerAll },
    .{ "B_flatdictG_new", &Flatdict.new },
    .{ "B_flatdictD_", Flatdict },
    .{ "B_flatdict_get", &Flatdict.get },
    .{ "B_flatdict_setitem", &Flatdict.setitem },
    .{ "B_flatdict_delitem", &Flatdict.delitem },
    .{ "B_flatdict_iterator_methods", &FlatdictIterator.methods },
    .{ "B_MappingD_flatdictD_", MappingD_flatdict },
    .{ "B_IndexedD_MappingD_flatdictD_", IndexedD_MappingD_flatdict },
    .{ "B_IIndexedD_MappingD_flatdictD_", IIndexedD_MappingD_flatdict },
    .{ "B_ShowD_flatdictD_", ShowD_flatdict },
    .{ "B_BoolD_flatdictD_", BoolD_flatdict },
};

comptime {
    common.exportAll(@This());
}
