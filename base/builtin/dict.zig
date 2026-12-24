// The dict: what generated code, the C runtime and the protocols call.
// hash_table.zig has its hash table.

const std = @import("std");
const common = @import("common.zig");
const hash_table = @import("hash_table.zig");
const idict = @import("idict.zig");
const int = @import("int.zig");
const wbar = @import("../rts/wbar.zig");

const Word = common.Word;
const Class = common.Class;
const Str = common.Str;
const Eq = common.Eq;
const Hashable = common.Hashable;
const Iterable = common.Iterable;
const Iterator = common.Iterator;
const List = common.List;
const Show = common.Show;
const State = common.State;
const Row = common.Row;
const Entry = hash_table.KeyValue;
const Table = hash_table.Table(Entry);
pub const Dict = hash_table.Header(Entry);
const init_size = hash_table.init_size;
const hashOf = hash_table.hashOf;

// DICT_ID and NONE_ID in registration.h
const class_id = 8;
const none_id = 0;

extern var B_dictG_methods: Class;
extern var B_idictG_methods: Class;
extern var B_IteratorG_methods: Class;
extern var B_ValueErrorG_methods: Class;

extern fn B_KeyError_raise(show_key: *Show, key: Word, message: *const Str) noreturn;
extern fn B_listD_new(capacity: i64) *List;
extern fn B_list_base_append(list: *List, x: Word) Word;
extern fn B_strD_join_par(left: u8, elems: *List, right: u8) *Str;
extern fn actStrUnfilled(nchars: i64, nbytes: i64) *Str;
extern fn actStrCopyTo(to: [*]u8, s: *Str) void;
extern fn @"$add_header"(id: c_int, blob_size: i64, state: *State) *Row;
extern fn @"$val_serialize"(id: c_int, val: *const anyopaque, state: *State) void;

// The classes of the tables //////////////////////////////////////////////////

export var B_dict_tableG_classes: [64]hash_table.TableClass = Table.classes("dict table");

// struct acton_gc_entries in rts/common.h
const GcEntries = opaque {};
extern const acton_gc_hash_key_value: GcEntries;
extern fn acton_gc_scan_descriptor(scan: *const anyopaque) usize;
extern fn acton_gc_scan_entries(addr: *anyopaque, descriptor: usize, entries: *anyopaque, env: usize, n: usize, e: *const GcEntries, top: *anyopaque, limit: *anyopaque) *anyopaque;

fn scan(t: *Table, top: *anyopaque, limit: *anyopaque, env: usize) callconv(.c) *anyopaque {
    return acton_gc_scan_entries(t, t.class.descriptor, t.entries(), env, @intCast(t.nentries), &acton_gc_hash_key_value, top, limit);
}

// Called by $register_builtin
export fn B_dict_register_tables() callconv(.c) void {
    Table.setScan(acton_gc_scan_descriptor(&scan));
}

// Changes /////////////////////////////////////////////////////////////////////

fn rebuild(d: *Dict, size: usize) void {
    // The new table is filled while only a local holds it
    wbar.store(&d.table, .rebuilt(d, size));
}

fn len(d: *const Dict) usize {
    return @intCast(d.numelements);
}

// Make room for more entries. When entries have been deleted, the new table
// can be smaller than the old one.
fn resize(d: *Dict) *Table {
    rebuild(d, hash_table.bucketCount(3 * len(d), init_size));
    return d.table.?;
}

// Whether d has room for one more entry
inline fn hasRoom(d: *const Dict) bool {
    const t = d.table orelse return false;
    return t.usable > 0;
}

export fn B_dict_base_setitem(d: *Dict, key: Word, value: Word) callconv(.c) Word {
    const t = if (hasRoom(d)) d.table.? else resize(d);
    const hash = t.hashFor(d.hashwit, key);
    const found = t.search(d.hashwit, hash, key, true);
    if (found.entry) |e| {
        if (e.value != value) wbar.store(&e.value, value);
        return null;
    }
    t.append(found.bucket, .{ .hash = hash, .key = key, .value = value });
    d.numelements += 1;
    return null;
}

export fn B_dict_base_setdefault(d: *Dict, key: Word, default: Word) callconv(.c) Word {
    const hash = hashOf(d.hashwit, key);
    var bucket: usize = undefined;
    if (d.table) |t| {
        const found = t.search(d.hashwit, hash, key, true);
        if (found.entry) |e| return e.value;
        bucket = found.bucket;
    }
    const t = if (hasRoom(d)) d.table.? else t: {
        const t = resize(d);
        bucket = t.freeBucket(hash);
        break :t t;
    };
    t.append(bucket, .{ .hash = hash, .key = key, .value = default });
    d.numelements += 1;
    return default;
}

export fn B_dict_base_pop(d: *Dict, key: Word, default: Word) callconv(.c) Word {
    if (d.numelements == 0) return default;
    const t = d.table.?;
    const found = t.search(d.hashwit, t.hashFor(d.hashwit, key), key, false);
    const e = found.entry orelse return default;
    if (t.size > init_size) t.clearBucket(found.bucket);
    const value = e.value;
    e.key = null;
    e.value = Entry.none.value;
    d.numelements -= 1;
    if (10 * d.numelements < t.size) _ = resize(d);
    return value;
}

export fn B_dict_base_delitem(d: *Dict, key: Word) callconv(.c) Word {
    _ = B_dict_base_pop(d, key, null);
    return null;
}

export fn B_dict_base_popitem(d: *Dict) callconv(.c) ?*common.Tuple {
    if (d.numelements == 0) return null;
    const t = d.table.?;
    var ix: usize = @intCast(t.nentries - 1);
    while (t.entries()[ix].isDeleted()) ix -= 1;
    const e = &t.entries()[ix];
    if (t.size > init_size) t.clearBucket(t.bucketOf(hashOf(d.hashwit, e.key), ix));
    d.numelements -= 1;
    t.nentries = @intCast(ix);
    const item = common.pair(e.key, e.value);
    e.key = null;
    e.value = null;
    return item;
}

export fn B_dict_base_update(d: *Dict, wit: *Iterable, other: Word) callconv(.c) Word {
    const it = wit.iter(other);
    while (it.next()) |item| setItem(d, item);
    return null;
}

inline fn setItem(d: *Dict, item: Word) void {
    const kv = @as(*common.Tuple, @ptrCast(@alignCast(item.?))).components();
    _ = B_dict_base_setitem(d, kv[0], kv[1]);
}

export fn B_dictD_reserve(d: *Dict, n: i64) callconv(.c) Word {
    if (n < 0) common.raise(&B_ValueErrorG_methods, "dict.reserve requires a nonnegative entry count");
    const more = n - d.numelements;
    if (more <= 0) return null;
    if (d.table) |t| {
        if (more <= t.usable) return null;
    }
    if (n > std.math.maxInt(c_int)) common.raiseNoMemory();
    // Rebuild at the current size if reclaiming deleted entries gives the
    // requested room
    const size: usize = if (d.table) |t| @intCast(t.size) else init_size;
    rebuild(d, hash_table.sizeFor(@intCast(n), size));
    return null;
}

// Construction ////////////////////////////////////////////////////////////////

// Add the items of iterable to d, which is empty
fn addItems(d: *Dict, iterable_wit: ?*Iterable, iterable: Word) void {
    const wit = iterable_wit orelse return;
    const x = iterable orelse return;
    var source: Dict = undefined;
    if (idict.itemsSource(d.hashwit, x, &source)) {
        d.numelements = source.numelements;
        const n = len(d);
        if (n > 0) wbar.store(&d.table, idict.tableOf(&source, n / 2));
        return;
    }
    const it = wit.iter(x);
    while (it.next()) |item| setItem(d, item);
}

export fn B_dictG_new(hashwit: *Hashable, wit: ?*Iterable, iterable: Word) callconv(.c) *Dict {
    const d = common.newIn(.normal, Dict{ .class = &B_dictG_methods, .hashwit = hashwit, .numelements = 0, .table = null });
    addItems(d, wit, iterable);
    return d;
}

export fn B_dictD___init__(d: *Dict, hashwit: *Hashable, wit: ?*Iterable, iterable: Word) callconv(.c) Word {
    wbar.store(&d.hashwit, hashwit);
    d.numelements = 0;
    d.table = null;
    addItems(d, wit, iterable);
    return null;
}

// Reads ///////////////////////////////////////////////////////////////////////

inline fn lookup(d: *const Dict, key: Word) ?*Entry {
    const t = d.table orelse return null;
    return t.find(d.hashwit, t.hashFor(d.hashwit, key), key);
}

export fn B_dict_bool(d: *Dict) callconv(.c) bool {
    return d.numelements > 0;
}

export fn B_dict_base_contains(d: *Dict, key: Word) callconv(.c) bool {
    return d.numelements != 0 and lookup(d, key) != null;
}

export fn B_dict_base_get(d: *Dict, key: Word, default: Word) callconv(.c) Word {
    return (lookup(d, key) orelse return default).value;
}

export fn B_dict_base_getitem(d: *Dict, key: Word, show_key: *Show) callconv(.c) Word {
    return (lookup(d, key) orelse raiseKeyError(d.numelements, show_key, key)).value;
}

// Constant messages, so that a raise allocates none
const empty_message = common.staticStr("getitem: empty dictionary");
const key_message = common.staticStr("getitem: key not in dictionary");

pub fn raiseKeyError(numelements: i64, show_key: *Show, key: Word) noreturn {
    @branchHint(.cold);
    B_KeyError_raise(show_key, key, if (numelements == 0) &empty_message else &key_message);
}

export fn B_dictD_get(d: *Dict, key: Word, default: Word) callconv(.c) Word {
    return B_dict_base_get(d, key, default);
}

export fn B_dict_base_str(d: *Dict, keys: *Show, values: *Show) callconv(.c) *Str {
    const parts = B_listD_new(d.numelements);
    if (d.table) |t| {
        for (t.entries()[0..@intCast(t.nentries)]) |*e| {
            if (e.isDeleted()) continue;
            const key = keys.repr(e.key);
            const value = values.repr(e.value);
            const part = actStrUnfilled(key.nchars + value.nchars + 1, key.nbytes + value.nbytes + 1);
            const to = @constCast(part.bytes.?);
            const n: usize = @intCast(key.nbytes);
            actStrCopyTo(to, key);
            to[n] = ':';
            actStrCopyTo(to + n + 1, value);
            _ = B_list_base_append(parts, part);
        }
    }
    return B_strD_join_par('{', parts, '}');
}

// Whether b has the entries of a
fn isPart(a: *const Dict, b: *const Dict, wit: *Eq) bool {
    if (a.numelements == 0) return true;
    const t = a.table.?;
    for (t.entries()[0..@intCast(t.nentries)]) |*e| {
        if (e.isDeleted()) continue;
        const other = lookup(b, e.key) orelse return false;
        if (wit.ne(e.value, other.value)) return false;
    }
    return true;
}

// Serialization ///////////////////////////////////////////////////////////////

pub fn serializePayload(d: *Dict, id: c_int, state: *State) void {
    const table = d.table;
    const size: i64 = if (table) |t| t.size else 0;
    const row = @"$add_header"(id, 4 + @divTrunc((size + 1) * @sizeOf(c_int), @sizeOf(Word)), state);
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

pub fn deserializePayload(d: *Dict, row: *Row, state: *State) void {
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
        common.raise(&B_ValueErrorG_methods, "invalid serialized dict");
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

// The objects that are serialized or restored, with the numbers of their rows
fn doneOf(state: *State) *Dict {
    return @ptrCast(@alignCast(state.done));
}

fn unboxed(state: *State) *common.Int {
    return @ptrCast(@alignCast(common.stepDeserialize(state).?));
}

export fn B_dictD___serialize__(d: *Dict, state: *State) callconv(.c) void {
    if (B_dict_base_get(doneOf(state), d, null)) |row_no| {
        const row: *common.Int = @ptrCast(@alignCast(row_no));
        return @"$val_serialize"(-class_id, &row.val, state);
    }
    _ = B_dict_base_setitem(doneOf(state), d, int.boxed(state.row_no));
    serializePayload(d, class_id, state);
}

export fn B_dictD___deserialize__(restored: ?*Dict, state: *State) callconv(.c) *Dict {
    const row = state.takeRow();
    if (row.class_id < 0) {
        const row_no: i64 = @bitCast(@intFromPtr(row.blob()[0]));
        return @ptrCast(@alignCast(B_dict_base_get(doneOf(state), int.boxed(row_no), null).?));
    }
    const d = restored orelse common.cleared(Dict, .normal, &B_dictG_methods);
    d.class = &B_dictG_methods;
    register(d, state);
    deserializePayload(d, row, state);
    return d;
}

// $DREGISTER in common.h: register x, which a deserializer allocated, under
// the number of its row before its attributes are restored, as they may lead
// back to it
pub fn register(x: Word, state: *State) void {
    _ = B_dict_base_setitem(doneOf(state), int.boxed(state.row_no - 1), x);
}

// Iterators ///////////////////////////////////////////////////////////////////

// struct B_IteratorD_dict, B_IteratorD_dict_values and B_IteratorD_dict_items,
// which give read of each entry
fn DictIterator(comptime name: [:0]const u8, comptime read: anytype) type {
    return extern struct {
        class: *const Methods = &methods,
        src: Word,
        // src as a dict
        data: ?*Dict,
        nxt: c_int = 0,

        const Self = @This();
        const Methods = common.IteratorClass(Self, Dict);

        pub var methods: Methods = .{
            .class = .{ .name = name, .superclass = &B_IteratorG_methods },
            .__init__ = init,
            .__serialize__ = serialize,
            .__deserialize__ = deserialize,
            .__next__ = next,
        };

        fn next(it: *Self, out: *Word) callconv(.c) bool {
            const t = it.data.?.table orelse return false;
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

        fn new(d: *Dict) callconv(.c) *Self {
            return common.newIn(.normal, Self{ .src = d, .data = d });
        }

        fn start(it: *Self, src: *Dict) callconv(.c) *Iterator {
            it.* = .{ .src = src, .data = src };
            return @ptrCast(it);
        }

        fn init(it: *Self, d: *Dict) callconv(.c) void {
            it.src = d;
            it.data = d;
            it.nxt = 0;
        }

        fn serialize(it: *Self, state: *State) callconv(.c) void {
            common.stepSerialize(it.src, state);
            common.stepSerialize(int.boxed(@as(i64, it.nxt)), state);
        }

        fn deserialize(restored: ?*Self, state: *State) callconv(.c) *Self {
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

        fn exportAs(comptime new_name: []const u8, comptime init_name: []const u8) void {
            @export(&methods, .{ .name = name ++ "G_methods" });
            @export(&new, .{ .name = name ++ "G_new" });
            @export(&new, .{ .name = new_name });
            @export(&start, .{ .name = init_name });
        }
    };
}

// src, a dict, an idict or null, as a dict
fn sourceOf(src: Word) ?*Dict {
    const d: *Dict = @ptrCast(@alignCast(src orelse return null));
    if (d.class != &B_dictG_methods and d.class != &B_idictG_methods)
        common.raise(&B_ValueErrorG_methods, "dict iterator source is not a dict");
    return d;
}

pub inline fn readKey(e: *const Entry) Word {
    return e.key;
}

pub inline fn readValue(e: *const Entry) Word {
    return e.value;
}

pub inline fn readItem(e: *const Entry) Word {
    return common.pair(e.key, e.value);
}

const Keys = DictIterator("B_IteratorD_dict", readKey);
const Values = DictIterator("B_IteratorD_dict_values", readValue);
pub const Items = DictIterator("B_IteratorD_dict_items", readItem);

comptime {
    Keys.exportAs("B_dict_base_key_iterator", "$dictD_U_keys_init");
    Values.exportAs("B_dict_base_values_iterator", "$dictD_U_values_init");
    Items.exportAs("B_dict_base_items_iterator", "$dictD_U_items_init");
}

// Protocols ///////////////////////////////////////////////////////////////////

// struct B_MappingD_dict
const MappingWitness = extern struct {
    class: *Class,
    parents: [7]*anyopaque,
    key: *Hashable,
};

export fn B_MappingD_dictD___iter__(_: *anyopaque, d: *Dict) callconv(.c) *Iterator {
    return @ptrCast(Keys.new(d));
}

export fn B_MappingD_dictD___fromiter__(wit: *MappingWitness, iterable_wit: ?*Iterable, iterable: Word) callconv(.c) *Dict {
    return B_dictG_new(wit.key, iterable_wit, iterable);
}

export fn B_MappingD_dictD___len__(_: *anyopaque, d: *Dict) callconv(.c) i64 {
    return d.numelements;
}

export fn B_MappingD_dictD___contains__(_: *anyopaque, d: *Dict, key: Word) callconv(.c) bool {
    return B_dict_base_contains(d, key);
}

export fn B_MappingD_dictD___containsnot__(_: *anyopaque, d: *Dict, key: Word) callconv(.c) bool {
    return !B_dict_base_contains(d, key);
}

export fn B_MappingD_dictD_get(_: *anyopaque, d: *Dict, key: Word) callconv(.c) Word {
    return B_dict_base_get(d, key, null);
}

export fn B_MappingD_dictD_get_def(_: *anyopaque, d: *Dict, key: Word, default: Word) callconv(.c) Word {
    return B_dict_base_get(d, key, default);
}

export fn B_MappingD_dictD_pop(_: *anyopaque, d: *Dict, key: Word) callconv(.c) Word {
    return B_dict_base_pop(d, key, null);
}

export fn B_MappingD_dictD_pop_def(_: *anyopaque, d: *Dict, key: Word, default: Word) callconv(.c) Word {
    return B_dict_base_pop(d, key, default);
}

export fn B_MappingD_dictD_keys(_: *anyopaque, d: *Dict) callconv(.c) *Iterator {
    return @ptrCast(Keys.new(d));
}

export fn B_MappingD_dictD_values(_: *anyopaque, d: *Dict) callconv(.c) *Iterator {
    return @ptrCast(Values.new(d));
}

export fn B_MappingD_dictD_items(_: *anyopaque, d: *Dict) callconv(.c) *Iterator {
    return @ptrCast(Items.new(d));
}

export fn B_MappingD_dictD_update(_: *anyopaque, d: *Dict, wit: *Iterable, other: Word) callconv(.c) Word {
    return B_dict_base_update(d, wit, other);
}

export fn B_MappingD_dictD_popitem(_: *anyopaque, d: *Dict) callconv(.c) ?*common.Tuple {
    return B_dict_base_popitem(d);
}

export fn B_MappingD_dictD_setdefault(_: *anyopaque, d: *Dict, key: Word, default: Word) callconv(.c) Word {
    return B_dict_base_setdefault(d, key, default);
}

// The start of struct B_IndexedD_MappingD_dict, B_IIndexedD_MappingD_dict and
// B_IIndexedD_IMappingD_idict
pub const IndexedWitness = extern struct {
    class: *Class,
    key_eq: *Eq,
    key_show: *Show,
};

export fn B_IndexedD_MappingD_dictD___getitem__(wit: *IndexedWitness, d: *Dict, key: Word) callconv(.c) Word {
    return B_dict_base_getitem(d, key, wit.key_show);
}

export fn B_IIndexedD_MappingD_dictD___getitem__(wit: *IndexedWitness, d: *Dict, key: Word) callconv(.c) Word {
    return B_dict_base_getitem(d, key, wit.key_show);
}

export fn B_IndexedD_MappingD_dictD___setitem__(_: *anyopaque, d: *Dict, key: Word, value: Word) callconv(.c) Word {
    return B_dict_base_setitem(d, key, value);
}

export fn B_IndexedD_MappingD_dictD___delitem__(_: *anyopaque, d: *Dict, key: Word) callconv(.c) Word {
    return B_dict_base_delitem(d, key);
}

// struct B_OrdD_dict and B_OrdD_idict
pub const OrdWitness = extern struct {
    class: *Class,
    key: *Hashable,
    value: *Eq,
};

export fn B_OrdD_dictD___eq__(wit: *OrdWitness, a: *Dict, b: *Dict) callconv(.c) bool {
    return a == b or (a.numelements == b.numelements and isPart(a, b, wit.value));
}

export fn B_OrdD_dictD___ne__(wit: *OrdWitness, a: *Dict, b: *Dict) callconv(.c) bool {
    return !B_OrdD_dictD___eq__(wit, a, b);
}

export fn B_OrdD_dictD___lt__(wit: *OrdWitness, a: *Dict, b: *Dict) callconv(.c) bool {
    return a.numelements < b.numelements and isPart(a, b, wit.value);
}

export fn B_OrdD_dictD___le__(wit: *OrdWitness, a: *Dict, b: *Dict) callconv(.c) bool {
    return a.numelements <= b.numelements and isPart(a, b, wit.value);
}

export fn B_OrdD_dictD___gt__(wit: *OrdWitness, a: *Dict, b: *Dict) callconv(.c) bool {
    return B_OrdD_dictD___lt__(wit, b, a);
}

export fn B_OrdD_dictD___ge__(wit: *OrdWitness, a: *Dict, b: *Dict) callconv(.c) bool {
    return B_OrdD_dictD___le__(wit, b, a);
}

export fn B_BoolD_dictD___bool__(_: *anyopaque, d: *Dict) callconv(.c) bool {
    return d.numelements > 0;
}

// struct B_ShowD_dict and B_ShowD_idict
pub const ShowWitness = extern struct {
    class: *Class,
    hash: *Hashable,
    key: *Show,
    value: *Show,
};

export fn B_ShowD_dictD___str__(wit: *ShowWitness, d: *Dict) callconv(.c) *Str {
    return B_dict_base_str(d, wit.key, wit.value);
}

export fn B_ShowD_dictD___repr__(wit: *ShowWitness, d: *Dict) callconv(.c) *Str {
    return B_dict_base_str(d, wit.key, wit.value);
}
