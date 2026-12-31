// The dict: what generated code, the C runtime and the protocols call.
// hash_table.zig has its hash table.

const std = @import("std");
const common = @import("common.zig");
const hash_table = @import("hash_table.zig");
const idict = @import("idict.zig");
const int = @import("int.zig");
const registration = @import("registration.zig");
const wbar = @import("../rts/wbar.zig");

const Word = common.Word;
const Class = common.Class;
const Str = common.Str;
const Eq = common.Eq;
const Hashable = common.Hashable;
const Iterable = common.Iterable;
const Iterator = common.Iterator;
const Tuple = common.Tuple;
const List = common.List;
const ListBase = common.Opaque("struct B_list_base");
const NoneType = common.Opaque("struct B_NoneType");
const Show = common.Show;
const State = common.State;
const Row = common.Row;
const Entry = hash_table.KeyValue;
const Table = hash_table.Table(Entry);
const init_size = hash_table.init_size;
const hashOf = hash_table.hashOf;
const Map = hash_table.Map(Entry);
const Idict = idict.Idict;

const class_id = registration.id("DICT_ID");
const none_id = registration.id("NONE_ID");

// struct B_dict
pub const Dict = extern struct {
    class: *Class,
    val: Map,

    pub const c_name = "struct B_dict";
    pub const c_fields = .{ .val = "" };

    fn new(hashwit: *Hashable, wit: ?*Iterable, iterable: Word) callconv(.c) *Dict {
        const d = common.new(Dict{ .class = &c.B_dictG_methods, .val = .{ .hashwit = hashwit } });
        d.addItems(wit, iterable);
        return d;
    }

    pub fn __init__(d: *Dict, hashwit: *Hashable, wit: ?*Iterable, iterable: Word) callconv(.c) ?*NoneType {
        wbar.store(&d.val.hashwit, hashwit);
        d.val.numelements = 0;
        d.val.table = null;
        d.addItems(wit, iterable);
        return null;
    }

    // Add the items of iterable to d, which is empty
    fn addItems(d: *Dict, iterable_wit: ?*Iterable, iterable: Word) void {
        const wit = iterable_wit orelse return;
        const x = iterable orelse return;
        var source: Idict = undefined;
        if (idict.itemsSource(d.val.hashwit, x, &source)) {
            d.val.numelements = source.val.numelements;
            const n = d.val.len();
            if (n > 0) wbar.store(&d.val.table, idict.tableOf(&source, n / 2));
            return;
        }
        const it = wit.iter(x);
        while (it.next()) |item| d.setPair(item);
    }

    pub fn reserve(d: *Dict, n: i64) callconv(.c) ?*NoneType {
        if (n < 0) common.raise(&c.B_ValueErrorG_methods, "dict.reserve requires a nonnegative entry count");
        const more = n - d.val.numelements;
        if (more <= 0) return null;
        if (d.val.table) |t| {
            if (more <= t.usable) return null;
        }
        if (n > std.math.maxInt(c_int)) common.raiseNoMemory();
        // Rebuild at the current size if reclaiming deleted entries gives the
        // requested room
        const size: usize = if (d.val.table) |t| @intCast(t.size) else init_size;
        d.rebuild(hash_table.sizeFor(@intCast(n), size));
        return null;
    }

    pub fn __serialize__(d: *Dict, state: *State) callconv(.c) void {
        if (!serializedBefore(d, class_id, state)) serializeMap(&d.val, class_id, state);
    }

    pub fn __deserialize__(restored: ?*Dict, state: *State) callconv(.c) *Dict {
        const row = state.takeRow();
        if (restoredBefore(row, state)) |x| return @ptrCast(@alignCast(x));
        const d = restored orelse common.cleared(Dict, common.kindOf(Dict), &c.B_dictG_methods);
        d.class = &c.B_dictG_methods;
        register(d, state);
        deserializeMap(&d.val, row, state);
        return d;
    }

    fn rebuild(d: *Dict, size: usize) void {
        // The new table is filled while only a local holds it
        wbar.store(&d.val.table, .rebuilt(&d.val, size));
    }

    // Make room for more entries. When entries have been deleted, the new table
    // can be smaller than the old one.
    fn resize(d: *Dict) *Table {
        d.rebuild(hash_table.bucketCount(3 * d.val.len(), init_size));
        return d.val.table.?;
    }

    // Whether d has room for one more entry
    inline fn hasRoom(d: *const Dict) bool {
        const t = d.val.table orelse return false;
        return t.usable > 0;
    }

    // What generated code calls for a dict without a witness

    fn @"bool"(d: *Dict) callconv(.c) bool {
        return d.val.numelements > 0;
    }

    fn contains(d: *Dict, key: Word) callconv(.c) bool {
        return d.val.numelements != 0 and d.val.lookup(key) != null;
    }

    pub fn get(d: *Dict, key: Word, default: Word) callconv(.c) Word {
        return (d.val.lookup(key) orelse return default).value;
    }

    fn getitem(d: *Dict, key: Word, show_key: *Show) callconv(.c) Word {
        return (d.val.lookup(key) orelse raiseKeyError(d.val.numelements, show_key, key)).value;
    }

    fn setitem(d: *Dict, key: Word, value: Word) callconv(.c) ?*NoneType {
        const t = if (d.hasRoom()) d.val.table.? else d.resize();
        const hash = t.hashFor(d.val.hashwit, key);
        const found = t.search(d.val.hashwit, hash, key, true);
        if (found.entry) |e| {
            if (e.value != value) wbar.store(&e.value, value);
            return null;
        }
        t.append(found.bucket, .{ .hash = hash, .key = key, .value = value });
        d.val.numelements += 1;
        return null;
    }

    inline fn setPair(d: *Dict, item: Word) void {
        const kv = @as(*Tuple, @ptrCast(@alignCast(item.?))).components();
        _ = d.setitem(kv[0], kv[1]);
    }

    fn setdefault(d: *Dict, key: Word, default: Word) callconv(.c) Word {
        const hash = hashOf(d.val.hashwit, key);
        var bucket: usize = undefined;
        if (d.val.table) |t| {
            const found = t.search(d.val.hashwit, hash, key, true);
            if (found.entry) |e| return e.value;
            bucket = found.bucket;
        }
        const t = if (d.hasRoom()) d.val.table.? else t: {
            const t = d.resize();
            bucket = t.freeBucket(hash);
            break :t t;
        };
        t.append(bucket, .{ .hash = hash, .key = key, .value = default });
        d.val.numelements += 1;
        return default;
    }

    fn pop(d: *Dict, key: Word, default: Word) callconv(.c) Word {
        if (d.val.numelements == 0) return default;
        const t = d.val.table.?;
        const found = t.search(d.val.hashwit, t.hashFor(d.val.hashwit, key), key, false);
        const e = found.entry orelse return default;
        if (t.size > init_size) t.clearBucket(found.bucket);
        const value = e.value;
        e.key = null;
        e.value = Entry.none.value;
        d.val.numelements -= 1;
        if (10 * d.val.numelements < t.size) _ = d.resize();
        return value;
    }

    fn delitem(d: *Dict, key: Word) callconv(.c) ?*NoneType {
        _ = d.pop(key, null);
        return null;
    }

    fn popitem(d: *Dict) callconv(.c) ?*Tuple {
        if (d.val.numelements == 0) return null;
        const t = d.val.table.?;
        var ix: usize = @intCast(t.nentries - 1);
        while (t.entries()[ix].isDeleted()) ix -= 1;
        const e = &t.entries()[ix];
        if (t.size > init_size) t.clearBucket(t.bucketOf(hashOf(d.val.hashwit, e.key), ix));
        d.val.numelements -= 1;
        t.nentries = @intCast(ix);
        const item = Tuple.pair(e.key, e.value);
        e.key = null;
        e.value = null;
        return item;
    }

    fn update(d: *Dict, wit: *Iterable, other: Word) callconv(.c) ?*NoneType {
        const it = wit.iter(other);
        while (it.next()) |item| d.setPair(item);
        return null;
    }

    fn text(d: *Dict, keys: *Show, values: *Show) callconv(.c) *Str {
        return textOf(&d.val, keys, values);
    }

    // Whether b has the entries of a
    fn isPart(a: *const Dict, b: *const Dict, wit: *Eq) bool {
        if (a.val.numelements == 0) return true;
        const t = a.val.table.?;
        for (t.entries()[0..@intCast(t.nentries)]) |*e| {
            if (e.isDeleted()) continue;
            const other = b.val.lookup(e.key) orelse return false;
            if (wit.ne(e.value, other.value)) return false;
        }
        return true;
    }
};

pub const IteratorD_dict = DictIterator("B_IteratorD_dict", readKey);
pub const IteratorD_dict_values = DictIterator("B_IteratorD_dict_values", readValue);
pub const IteratorD_dict_items = DictIterator("B_IteratorD_dict_items", readItem);

// struct B_IteratorD_dict, B_IteratorD_dict_values and B_IteratorD_dict_items,
// which give read of each entry
fn DictIterator(comptime name: [:0]const u8, comptime read: anytype) type {
    return extern struct {
        class: *const Methods = &methods,
        src: Word,
        // src as a dict
        data: ?*Dict,
        nxt: c_int = 0,

        pub const c_name = "struct " ++ name;

        const Self = @This();
        const Methods = common.IteratorClass(Self, Dict);

        fn new(d: *Dict) callconv(.c) *Iterator {
            return @ptrCast(common.new(Self{ .src = d, .data = d }));
        }

        // src is a dict
        fn start(it: *Self, src: Word) callconv(.c) *Iterator {
            it.* = .{ .src = src, .data = @ptrCast(@alignCast(src)) };
            return @ptrCast(it);
        }

        fn __init__(it: *Self, d: *Dict) callconv(.c) void {
            it.src = d;
            it.data = d;
            it.nxt = 0;
        }

        fn __next__(it: *Self, out: *Word) callconv(.c) bool {
            const t = it.data.?.val.table orelse return false;
            const n: c_int = @truncate(t.nentries);
            var i = it.nxt;
            while (i < n) : (i += 1) {
                const e = &t.entries()[@intCast(i)];
                if (!e.isDeleted()) {
                    it.nxt = i + 1;
                    out.* = read(e);
                    return true;
                }
            }
            return false;
        }

        fn __serialize__(it: *Self, state: *State) callconv(.c) void {
            common.stepSerialize(it.src, state);
            common.stepSerialize(int.boxed(@as(i64, it.nxt)), state);
        }

        fn __deserialize__(restored: ?*Self, state: *State) callconv(.c) *Self {
            const it = restored orelse it: {
                const it = common.cleared(Self, common.kindOf(Self), &methods);
                register(it, state);
                break :it it;
            };
            wbar.store(&it.src, common.stepDeserialize(state));
            wbar.store(&it.data, sourceOf(it.src));
            it.nxt = @truncate(unboxed(state).val);
            return it;
        }

        pub var methods: Methods = .{
            .class = .{ .name = name, .descriptor = common.descriptor(Self), .superclass = &c.B_IteratorG_methods },
            .__init__ = __init__,
            .__serialize__ = __serialize__,
            .__deserialize__ = __deserialize__,
            .__next__ = __next__,
        };
    };
}

// src, a dict, an idict or null, as a dict
fn sourceOf(src: Word) ?*Dict {
    const d: *Dict = @ptrCast(@alignCast(src orelse return null));
    if (d.class != &c.B_dictG_methods and d.class != &c.B_idictG_methods)
        common.raise(&c.B_ValueErrorG_methods, "dict iterator source is not a dict");
    return d;
}

pub inline fn readKey(e: anytype) Word {
    return e.key;
}

pub inline fn readValue(e: *const Entry) Word {
    return e.value;
}

pub inline fn readItem(e: *const Entry) Word {
    return Tuple.pair(e.key, e.value);
}

// The start of struct B_MappingD_dict
const MappingD_dict = extern struct {
    class: *Class,
    parents: [7]*anyopaque,
    key: *Hashable,

    pub const c_start = "struct B_MappingD_dict";
    pub const c_fields = .{
        .parents = [_][]const u8{
            "W_EqD_AD_Container", "W_EqD_AD_IMapping",  "W_ShowD_AD_IMapping", "W_IIndexed",
            "W_EqD_AD_Mapping",   "W_ShowD_AD_Mapping", "W_Indexed",
        },
        .key = "W_HashableD_AD_MappingD_dict",
    };

    pub fn __iter__(_: ?*MappingD_dict, d: *Dict) callconv(.c) *Iterator {
        return IteratorD_dict.new(d);
    }

    pub fn __fromiter__(wit: *MappingD_dict, iterable_wit: ?*Iterable, iterable: Word) callconv(.c) *Dict {
        return Dict.new(wit.key, iterable_wit, iterable);
    }

    pub fn __len__(_: ?*MappingD_dict, d: *Dict) callconv(.c) i64 {
        return d.val.numelements;
    }

    pub fn __contains__(_: ?*MappingD_dict, d: *Dict, key: Word) callconv(.c) bool {
        return d.contains(key);
    }

    pub fn __containsnot__(_: ?*MappingD_dict, d: *Dict, key: Word) callconv(.c) bool {
        return !d.contains(key);
    }

    pub fn get(_: ?*MappingD_dict, d: *Dict, key: Word) callconv(.c) Word {
        return d.get(key, null);
    }

    pub fn get_def(_: ?*MappingD_dict, d: *Dict, key: Word, default: Word) callconv(.c) Word {
        return d.get(key, default);
    }

    pub fn pop(_: ?*MappingD_dict, d: *Dict, key: Word) callconv(.c) Word {
        return d.pop(key, null);
    }

    pub fn pop_def(_: ?*MappingD_dict, d: *Dict, key: Word, default: Word) callconv(.c) Word {
        return d.pop(key, default);
    }

    pub fn keys(_: ?*MappingD_dict, d: *Dict) callconv(.c) *Iterator {
        return IteratorD_dict.new(d);
    }

    pub fn values(_: ?*MappingD_dict, d: *Dict) callconv(.c) *Iterator {
        return IteratorD_dict_values.new(d);
    }

    pub fn items(_: ?*MappingD_dict, d: *Dict) callconv(.c) *Iterator {
        return IteratorD_dict_items.new(d);
    }

    pub fn update(_: ?*MappingD_dict, d: *Dict, wit: *Iterable, other: Word) callconv(.c) ?*NoneType {
        return d.update(wit, other);
    }

    pub fn popitem(_: ?*MappingD_dict, d: *Dict) callconv(.c) ?*Tuple {
        return d.popitem();
    }

    pub fn setdefault(_: ?*MappingD_dict, d: *Dict, key: Word, default: Word) callconv(.c) Word {
        return d.setdefault(key, default);
    }
};

// The start of struct B_IndexedD_MappingD_dict
const IndexedD_MappingD_dict = extern struct {
    class: *Class,
    key_eq: *Eq,
    key_show: *Show,

    pub const c_start = "struct B_IndexedD_MappingD_dict";
    pub const c_fields = .{ .key_eq = "W_EqD_AD_IIndexed", .key_show = "W_ShowD_AD_IIndexed" };

    pub fn __getitem__(wit: *IndexedD_MappingD_dict, d: *Dict, key: Word) callconv(.c) Word {
        return d.getitem(key, wit.key_show);
    }

    pub fn __setitem__(_: ?*IndexedD_MappingD_dict, d: *Dict, key: Word, value: Word) callconv(.c) ?*NoneType {
        return d.setitem(key, value);
    }

    pub fn __delitem__(_: ?*IndexedD_MappingD_dict, d: *Dict, key: Word) callconv(.c) ?*NoneType {
        return d.delitem(key);
    }
};

// The start of struct B_IIndexedD_MappingD_dict
const IIndexedD_MappingD_dict = extern struct {
    class: *Class,
    key_eq: *Eq,
    key_show: *Show,

    pub const c_start = "struct B_IIndexedD_MappingD_dict";
    pub const c_fields = .{ .key_eq = "W_EqD_AD_IIndexed", .key_show = "W_ShowD_AD_IIndexed" };

    pub fn __getitem__(wit: *IIndexedD_MappingD_dict, d: *Dict, key: Word) callconv(.c) Word {
        return d.getitem(key, wit.key_show);
    }
};

// struct B_OrdD_dict
const OrdD_dict = extern struct {
    class: *Class,
    key: *Hashable,
    value: *Eq,

    pub const c_name = "struct B_OrdD_dict";
    pub const c_fields = .{ .key = "W_HashableD_AD_OrdD_dict", .value = "W_EqD_BD_OrdD_dict" };

    pub fn __eq__(wit: *OrdD_dict, a: *Dict, b: *Dict) callconv(.c) bool {
        return a == b or (a.val.numelements == b.val.numelements and a.isPart(b, wit.value));
    }

    pub fn __ne__(wit: *OrdD_dict, a: *Dict, b: *Dict) callconv(.c) bool {
        return !wit.__eq__(a, b);
    }

    pub fn __lt__(wit: *OrdD_dict, a: *Dict, b: *Dict) callconv(.c) bool {
        return a.val.numelements < b.val.numelements and a.isPart(b, wit.value);
    }

    pub fn __le__(wit: *OrdD_dict, a: *Dict, b: *Dict) callconv(.c) bool {
        return a.val.numelements <= b.val.numelements and a.isPart(b, wit.value);
    }

    pub fn __gt__(wit: *OrdD_dict, a: *Dict, b: *Dict) callconv(.c) bool {
        return wit.__lt__(b, a);
    }

    pub fn __ge__(wit: *OrdD_dict, a: *Dict, b: *Dict) callconv(.c) bool {
        return wit.__le__(b, a);
    }
};

const BoolD_dict = opaque {
    pub const c_name = "struct B_BoolD_dict";

    pub fn __bool__(_: ?*BoolD_dict, d: *Dict) callconv(.c) bool {
        return d.bool();
    }
};

// struct B_ShowD_dict
const ShowD_dict = extern struct {
    class: *Class,
    hash: *Hashable,
    key: *Show,
    value: *Show,

    pub const c_name = "struct B_ShowD_dict";
    pub const c_fields = .{
        .hash = "W_HashableD_AD_ShowD_dict",
        .key = "W_ShowD_AD_ShowD_dict",
        .value = "W_ShowD_BD_ShowD_dict",
    };

    pub fn __str__(wit: *ShowD_dict, d: *Dict) callconv(.c) *Str {
        return d.text(wit.key, wit.value);
    }

    pub fn __repr__(wit: *ShowD_dict, d: *Dict) callconv(.c) *Str {
        return d.text(wit.key, wit.value);
    }
};

// What dict and idict share ///////////////////////////////////////////////////

pub fn raiseKeyError(numelements: i64, show_key: *Show, key: Word) noreturn {
    @branchHint(.cold);
    c.B_KeyError_raise(show_key, key, @constCast(if (numelements == 0) &empty_message else &key_message));
}

// Constant messages, so that a raise allocates none
const empty_message = common.staticStr("getitem: empty dictionary");
const key_message = common.staticStr("getitem: key not in dictionary");

// The text of a flat map: "{key:value, ...}"
pub fn textOf(d: *const Map, keys: *Show, values: *Show) *Str {
    const parts = c.B_listD_new(d.numelements);
    if (d.table) |t| {
        for (t.entries()[0..@intCast(t.nentries)]) |*e| {
            if (e.isDeleted()) continue;
            _ = c.B_list_base_append(@ptrCast(parts), pairText(e.key, e.value, keys, values));
        }
    }
    return c.B_strD_join_par('{', parts, '}');
}

// "key:value"
pub fn pairText(k: Word, v: Word, keys: *Show, values: *Show) *Str {
    const key = keys.repr(k);
    const value = values.repr(v);
    const pair = c.actStrUnfilled(key.nchars + value.nchars + 1, key.nbytes + value.nbytes + 1);
    const to = @constCast(pair.bytes.?);
    const n: usize = @intCast(key.nbytes);
    c.actStrCopyTo(to, key);
    to[n] = ':';
    c.actStrCopyTo(to + n + 1, value);
    return pair;
}

pub fn serializeMap(d: *const Map, id: c_int, state: *State) void {
    const table = d.table;
    const size: i64 = if (table) |t| t.size else 0;
    const row = c.@"$add_header"(id, 4 + @divTrunc((size + 1) * @sizeOf(c_int), @sizeOf(Word)), state);
    const blob: [*]i64 = @ptrCast(row.blob());
    blob[0] = d.numelements;
    blob[1] = size;
    blob[2] = if (table) |t| t.usable else 0;
    blob[3] = if (table) |t| t.nentries else 0;
    // Empty containers need their Hashable witness too. Traverse it normally
    // so generic/user-defined witnesses retain their fields and sharing.
    common.stepSerialize(d.hashwit, state);
    const t = table orelse return;
    const indices: [*]c_int = @ptrCast(blob + 4);
    @memcpy(indices[0..@intCast(size)], t.indices());
    for (t.entries()[0..@intCast(t.nentries)]) |*e| {
        // Live entries start with a u64 hash. A None row marks a deleted slot
        if (e.isDeleted()) {
            common.stepSerialize(null, state);
            continue;
        }
        common.stepSerialize(int.boxed(e.hash), state);
        common.stepSerialize(e.key, state);
        common.stepSerialize(e.value, state);
    }
}

pub fn deserializeMap(d: *Map, row: *Row, state: *State) void {
    wbar.store(&d.hashwit, @ptrCast(@alignCast(common.stepDeserialize(state).?)));
    const blob: [*]const i64 = @ptrCast(row.blob());
    d.numelements = blob[0];
    const size = blob[1];
    if (size == 0) {
        d.table = null;
        return;
    }
    // The collector scans the entries that nentries counts, and inserts fill
    // the usable entries after them, which must all be in the table
    const usable = blob[2];
    const nentries = blob[3];
    if (size < init_size or size & (size - 1) != 0 or nentries < 0 or usable < 0 or
        nentries > @divTrunc(2 *% size, 3) - usable)
        common.raise(&c.B_ValueErrorG_methods, "invalid serialized dict");
    // The table is filled while only a local holds it, then stored into d,
    // which the --db restore may have allocated in an earlier pass
    const t: *Table = .init(@intCast(size));
    t.usable = usable;
    t.nentries = nentries;
    const indices: [*]const c_int = @ptrCast(blob + 4);
    @memcpy(t.indices()[0..@intCast(size)], indices);
    for (t.entries()[0..@intCast(nentries)]) |*e| {
        if (state.row.?.class_id == none_id) {
            _ = common.stepDeserialize(state);
            e.* = .none;
            continue;
        }
        e.hash = @bitCast(unboxed(state).val);
        e.key = common.stepDeserialize(state);
        e.value = common.stepDeserialize(state);
    }
    wbar.store(&d.table, t);
}

// Rows ///////////////////////////////////////////////////////////////////////

// The objects that are serialized or restored, with the numbers of their rows
fn doneOf(state: *State) *Dict {
    return @ptrCast(@alignCast(state.done));
}

pub fn unboxed(state: *State) *common.Int {
    return @ptrCast(@alignCast(common.stepDeserialize(state).?));
}

// Serialize the number of the row of x, a dict or a set of class id, if it has
// been serialized. Else register x under the number of the next row.
pub fn serializedBefore(x: Word, id: c_int, state: *State) bool {
    if (doneOf(state).get(x, null)) |row_no| {
        const row: *common.Int = @ptrCast(@alignCast(row_no));
        c.@"$val_serialize"(-id, &row.val, state);
        return true;
    }
    _ = doneOf(state).setitem(x, int.boxed(state.row_no));
    return false;
}

// The object that row, from serializedBefore, stands for
pub fn restoredBefore(row: *Row, state: *State) ?*anyopaque {
    if (row.class_id >= 0) return null;
    const row_no: i64 = @bitCast(@intFromPtr(row.blob()[0]));
    return doneOf(state).get(int.boxed(row_no), null).?;
}

// The idict or iset to restore, registered under the number of its row
pub fn restoredValue(comptime D: type, class: *Class, restored: ?*D, state: *State) *D {
    const d = restored orelse d: {
        const d = common.cleared(D, common.kindOf(D), class);
        register(d, state);
        break :d d;
    };
    d.class = class;
    return d;
}

// $DREGISTER in common.h: register x, which a deserializer allocated, under
// the number of its row before its attributes are restored, as they may lead
// back to it
pub fn register(x: Word, state: *State) void {
    _ = doneOf(state).setitem(int.boxed(state.row_no - 1), x);
}

// The classes of the tables //////////////////////////////////////////////////

var table_classes: [64]hash_table.TableClass = Table.classes("dict table");

// Called by $register_builtin
fn registerTables() callconv(.c) void {
    hash_table.registerScan(Table, &table_classes);
}

// What this file uses of C
pub const c = struct {
    pub extern var B_dictG_methods: Class;
    pub extern var B_idictG_methods: Class;
    pub extern var B_IteratorG_methods: Class;
    pub extern var B_ValueErrorG_methods: Class;

    pub extern fn B_KeyError_raise(show_key: *Show, key: Word, message: ?*Str) noreturn;
    pub extern fn B_listD_new(capacity: i64) *List;
    pub extern fn B_list_base_append(list: *ListBase, x: Word) ?*NoneType;
    pub extern fn B_strD_join_par(left: c_char, elems: *List, right: c_char) *Str;
    pub extern fn actStrUnfilled(nchars: i64, nbytes: i64) *Str;
    pub extern fn actStrCopyTo(to: [*]u8, s: *Str) void;
    pub extern fn @"$add_header"(id: c_int, blob_size: i64, state: *State) *Row;
    pub extern fn @"$val_serialize"(id: c_int, val: *anyopaque, state: *State) void;
};

// What this file exports
pub const c_exports = .{
    .{ "B_dict_tableG_classes", &table_classes },
    .{ "B_dict_register_tables", &registerTables },
    .{ "B_dictG_new", &Dict.new },
    .{ "B_dictD_", Dict },
    .{ "B_dict_bool", &Dict.bool },
    .{ "B_dict_base_contains", &Dict.contains },
    .{ "B_dict_base_get", &Dict.get },
    .{ "B_dict_base_getitem", &Dict.getitem },
    .{ "B_dict_base_setitem", &Dict.setitem },
    .{ "B_dict_base_setdefault", &Dict.setdefault },
    .{ "B_dict_base_pop", &Dict.pop },
    .{ "B_dict_base_delitem", &Dict.delitem },
    .{ "B_dict_base_popitem", &Dict.popitem },
    .{ "B_dict_base_update", &Dict.update },
    .{ "B_dict_base_str", &Dict.text },
    .{ "B_IteratorD_dictG_methods", &IteratorD_dict.methods },
    .{ "B_dict_base_key_iterator", &IteratorD_dict.new },
    .{ "$dictD_U_keys_init", &IteratorD_dict.start },
    .{ "B_IteratorD_dict_valuesG_methods", &IteratorD_dict_values.methods },
    .{ "B_dict_base_values_iterator", &IteratorD_dict_values.new },
    .{ "$dictD_U_values_init", &IteratorD_dict_values.start },
    .{ "B_IteratorD_dict_itemsG_methods", &IteratorD_dict_items.methods },
    .{ "B_dict_base_items_iterator", &IteratorD_dict_items.new },
    .{ "$dictD_U_items_init", &IteratorD_dict_items.start },
    .{ "B_MappingD_dictD_", MappingD_dict },
    .{ "B_IndexedD_MappingD_dictD_", IndexedD_MappingD_dict },
    .{ "B_IIndexedD_MappingD_dictD_", IIndexedD_MappingD_dict },
    .{ "B_OrdD_dictD_", OrdD_dict },
    .{ "B_BoolD_dictD_", BoolD_dict },
    .{ "B_ShowD_dictD_", ShowD_dict },
};

comptime {
    common.exportAll(@This());
}
