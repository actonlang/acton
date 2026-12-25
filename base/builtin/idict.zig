// The immutable dict: what generated code, the C runtime and the protocols
// call. hash_table.zig has the table of a flat one, and hash_tree.zig the
// other form and the operations.

const std = @import("std");
const common = @import("common.zig");
const hash_table = @import("hash_table.zig");
const dict = @import("dict.zig");
const int = @import("int.zig");
const wbar = @import("../rts/wbar.zig");

const Word = common.Word;
const Class = common.Class;
const Str = common.Str;
const Hashable = common.Hashable;
const Iterable = common.Iterable;
const Iterator = common.Iterator;
const List = common.List;
const Show = common.Show;
const State = common.State;
const Tuple = common.Tuple;
const Dict = dict.Dict;

// IDICT_ID in registration.h
const class_id = 72;

const impl = @import("hash_tree.zig").Values(dict.Dict, "idict", &B_idictG_methods);
const Idict = impl.Value;
const Draft = Idict.Draft;
const Iter = impl.Iter;

extern var B_idictG_methods: Class;
extern var B_IteratorG_methods: Class;
extern var B_CollectionD_SequenceD_listG_instance: Iterable;

extern fn B_dict_base_str(d: *const Dict, keys: *Show, values: *Show) *Str;
extern fn @"$FORMAT_len"(format: [*:0]const u8, nbytes: i64, ...) *Str;

export fn B_idict_bool(d: *Idict) callconv(.c) bool {
    return d.numelements > 0;
}

export fn B_idict_contains(d: *Idict, key: Word) callconv(.c) bool {
    return impl.lookup(d, key) != null;
}

export fn B_idict_get(d: *Idict, key: Word, default: Word) callconv(.c) Word {
    return (impl.lookup(d, key) orelse return default).value;
}

export fn B_idict_getitem(d: *Idict, key: Word, show_key: *Show) callconv(.c) Word {
    return (impl.lookup(d, key) orelse dict.raiseKeyError(d.numelements, show_key, key)).value;
}

export fn B_idict_or(a: *Idict, b: *Idict) callconv(.c) *Idict {
    return impl.either(a, b);
}

export fn B_idict_and(a: *Idict, b: *Idict) callconv(.c) *Idict {
    return impl.both(a, b);
}

export fn B_idict_sub(a: *Idict, b: *Idict) callconv(.c) *Idict {
    return impl.without(a, b);
}

export fn B_idict_xor(a: *Idict, b: *Idict) callconv(.c) *Idict {
    return impl.oneOf(a, b);
}

// Construction, freeze and formatting /////////////////////////////////////////

// If iterable is an iterator over all the items of a dict or an idict that
// hashes its keys as wit does, the idict it reads, or a flat one with the
// entries of the dict, in source. The iterator is then at its end.
pub fn itemsSource(wit: *Hashable, iterable: *anyopaque, source: *Idict) bool {
    const start: **const anyopaque = @ptrCast(@alignCast(iterable));
    if (start.* == @as(*const anyopaque, &dict.Items.methods)) {
        const it: *dict.Items = @ptrCast(start);
        if (it.nxt != 0 or !hash_table.sameHashing(wit, it.data.?.hashwit)) return false;
        source.* = it.data.?.*;
        if (source.table) |t| it.nxt = @intCast(t.nentries);
    } else if (start.* == @as(*const anyopaque, &B_IteratorD_idict_itemsG_methods)) {
        const it: *Iter = @ptrCast(start);
        if (it.nxt != 0 or !hash_table.sameHashing(wit, it.src.hashwit)) return false;
        source.* = it.src.*;
        it.nxt = it.end;
    } else {
        return false;
    }
    source.class = &B_idictG_methods;
    source.hashwit = wit;
    return true;
}

export fn B_idictG_new(hashwit: *Hashable, iterable_wit: ?*Iterable, iterable: Word) callconv(.c) *Idict {
    const wit = iterable_wit orelse return impl.newValue(.{ .hashwit = hashwit });
    const x = iterable orelse return impl.newValue(.{ .hashwit = hashwit });
    var source: Idict = undefined;
    if (itemsSource(hashwit, x, &source)) return impl.newValue(impl.copy(&source, 0));
    var w: Draft = .empty(hashwit);
    if (wit == &B_CollectionD_SequenceD_listG_instance) {
        const list: *List = @ptrCast(@alignCast(x));
        const n: usize = @intCast(list.length);
        for (0..n) |i| put(&w, list.data.?[i], n - i);
    } else {
        const it = wit.iter(x);
        while (it.next()) |item| put(&w, item, @intCast(w.d.numelements + 1));
    }
    return impl.newValue(w.d);
}

// A table with the entries of d, which has some, and with room for more. It is
// no Idict, whose place on the stack could keep the table alive after its last
// use.
pub fn tableOf(d: *const Idict, room: usize) *hash_table.Table(hash_table.KeyValue) {
    if (d.isChanged()) return impl.flat(d, room).table.?;
    return .rebuilt(d, hash_table.sizeFor(d.len() + room, hash_table.init_size));
}

fn put(w: *Draft, item: Word, room: usize) void {
    const kv = @as(*Tuple, @ptrCast(@alignCast(item.?))).components();
    w.put(.{ .hash = 0, .key = kv[0], .value = kv[1] }, room);
}

export fn B_idictD___init__(self: *Idict, hashwit: *Hashable, wit: ?*Iterable, iterable: Word) callconv(.c) Word {
    const d = B_idictG_new(hashwit, wit, iterable);
    self.hashwit = d.hashwit;
    self.numelements = d.numelements;
    self.table = d.table;
    return null;
}

// A flat idict with the entries of d in a table of its own
export fn B_FreezeD_dictD_freeze(_: *anyopaque, d: *Dict) callconv(.c) *Idict {
    return impl.newValue(impl.copy(d, 0));
}

export fn B_idict_str(d: *Idict, keys: *Show, values: *Show) callconv(.c) *Str {
    const f = impl.flat(d, 0);
    return @"$FORMAT_len"("idict(%s)", 9, B_dict_base_str(&f, keys, values));
}

// Serialization ///////////////////////////////////////////////////////////////

// An idict is restored flat
export fn B_idictD___serialize__(d: *Idict, state: *State) callconv(.c) void {
    var f = impl.flat(d, 0);
    dict.serializePayload(&f, class_id, state);
}

export fn B_idictD___deserialize__(restored: ?*Idict, state: *State) callconv(.c) *Idict {
    const d = dict.restoredValue(Idict, &B_idictG_methods, restored, state);
    dict.deserializePayload(d, state.takeRow(), state);
    return d;
}

// Iterators ///////////////////////////////////////////////////////////////////

export fn B_idict_iter_start(it: *Iter, src: *Idict) callconv(.c) void {
    it.start(src);
}

// The table that src is restored with holds the entries of an idict with
// changes without the deleted ones, so the next position is the number of
// entries before it. A flat idict keeps its positions.
fn serializeIter(it: *Iter, state: *State) callconv(.c) void {
    var nxt = it.nxt;
    if (it.src.isChanged()) {
        var all: Iter = undefined;
        all.start(it.src);
        nxt = 0;
        while (all.next() != null and all.nxt <= it.nxt) nxt += 1;
    }
    common.stepSerialize(it.src, state);
    common.stepSerialize(int.boxed(nxt), state);
}

const Methods = common.IteratorClass(Iter, Idict);

// The contents of class, the class struct of the iterators over the values of
// V, idicts or isets, that give read of each entry
pub fn iteratorClass(
    comptime V: type,
    comptime class: *const common.IteratorClass(V.Iter, V.Value),
    comptime name: [:0]const u8,
    comptime serialize: *const fn (*V.Iter, *State) callconv(.c) void,
    comptime read: anytype,
) common.IteratorClass(V.Iter, V.Value) {
    const own = struct {
        fn init(it: *V.Iter, src: *V.Value) callconv(.c) void {
            it.start(src);
        }

        fn deserialize(restored: ?*V.Iter, state: *State) callconv(.c) *V.Iter {
            const it = restored orelse it: {
                const it = common.cleared(V.Iter, common.kindOf(V.Iter), class);
                dict.register(it, state);
                break :it it;
            };
            wbar.store(&it.src, @ptrCast(@alignCast(common.stepDeserialize(state).?)));
            it.nxt = @as(*common.Int, @ptrCast(@alignCast(common.stepDeserialize(state).?))).val;
            // src may not have its entries yet, so the first __next__ sets the
            // rest
            it.end = std.math.maxInt(i64);
            it.run_end = 0;
            it.base = 0;
            it.leaf = 0;
            return it;
        }
    };
    return .{
        .class = .{ .name = name, .superclass = &B_IteratorG_methods },
        .__init__ = &own.init,
        .__serialize__ = serialize,
        .__deserialize__ = &own.deserialize,
        .__next__ = &V.Iter.Next(read).next,
    };
}

export var B_IteratorD_idict_keysG_methods: Methods =
    iteratorClass(impl, &B_IteratorD_idict_keysG_methods, "B_IteratorD_idict_keys", &serializeIter, dict.readKey);
export var B_IteratorD_idict_valuesG_methods: Methods =
    iteratorClass(impl, &B_IteratorD_idict_valuesG_methods, "B_IteratorD_idict_values", &serializeIter, dict.readValue);
export var B_IteratorD_idict_itemsG_methods: Methods =
    iteratorClass(impl, &B_IteratorD_idict_itemsG_methods, "B_IteratorD_idict_items", &serializeIter, dict.readItem);

export fn B_idict_keys(d: *Idict) callconv(.c) *Iterator {
    return @ptrCast(Iter.new(&B_IteratorD_idict_keysG_methods, d));
}

export fn B_idict_values(d: *Idict) callconv(.c) *Iterator {
    return @ptrCast(Iter.new(&B_IteratorD_idict_valuesG_methods, d));
}

export fn B_idict_items(d: *Idict) callconv(.c) *Iterator {
    return @ptrCast(Iter.new(&B_IteratorD_idict_itemsG_methods, d));
}

// Protocols ///////////////////////////////////////////////////////////////////

// struct B_IMappingD_idict
const MappingWitness = extern struct {
    class: *Class,
    parents: [4]*anyopaque,
    key: *Hashable,
};

export fn B_IMappingD_idictD___iter__(_: *anyopaque, d: *Idict) callconv(.c) *Iterator {
    return B_idict_keys(d);
}

export fn B_IMappingD_idictD___fromiter__(wit: *MappingWitness, iterable_wit: ?*Iterable, iterable: Word) callconv(.c) *Idict {
    return B_idictG_new(wit.key, iterable_wit, iterable);
}

export fn B_IMappingD_idictD___len__(_: *anyopaque, d: *Idict) callconv(.c) i64 {
    return d.numelements;
}

export fn B_IMappingD_idictD___contains__(_: *anyopaque, d: *Idict, key: Word) callconv(.c) bool {
    return B_idict_contains(d, key);
}

export fn B_IMappingD_idictD___containsnot__(_: *anyopaque, d: *Idict, key: Word) callconv(.c) bool {
    return !B_idict_contains(d, key);
}

export fn B_IMappingD_idictD_get(_: *anyopaque, d: *Idict, key: Word) callconv(.c) Word {
    return B_idict_get(d, key, null);
}

export fn B_IMappingD_idictD_get_def(_: *anyopaque, d: *Idict, key: Word, default: Word) callconv(.c) Word {
    return B_idict_get(d, key, default);
}

export fn B_IMappingD_idictD_keys(_: *anyopaque, d: *Idict) callconv(.c) *Iterator {
    return B_idict_keys(d);
}

export fn B_IMappingD_idictD_values(_: *anyopaque, d: *Idict) callconv(.c) *Iterator {
    return B_idict_values(d);
}

export fn B_IMappingD_idictD_items(_: *anyopaque, d: *Idict) callconv(.c) *Iterator {
    return B_idict_items(d);
}

export fn B_IIndexedD_IMappingD_idictD___getitem__(wit: *dict.IndexedWitness, d: *Idict, key: Word) callconv(.c) Word {
    return B_idict_getitem(d, key, wit.key_show);
}

export fn B_LogicalD_idictD___and__(_: *anyopaque, a: *Idict, b: *Idict) callconv(.c) *Idict {
    return impl.both(a, b);
}

export fn B_LogicalD_idictD___or__(_: *anyopaque, a: *Idict, b: *Idict) callconv(.c) *Idict {
    return impl.either(a, b);
}

export fn B_LogicalD_idictD___xor__(_: *anyopaque, a: *Idict, b: *Idict) callconv(.c) *Idict {
    return impl.oneOf(a, b);
}

export fn B_MinusD_idictD___sub__(_: *anyopaque, a: *Idict, b: *Idict) callconv(.c) *Idict {
    return impl.without(a, b);
}

export fn B_OrdD_idictD___eq__(wit: *dict.OrdWitness, a: *Idict, b: *Idict) callconv(.c) bool {
    return a == b or (a.numelements == b.numelements and impl.isPart(a, b, wit.value));
}

export fn B_OrdD_idictD___ne__(wit: *dict.OrdWitness, a: *Idict, b: *Idict) callconv(.c) bool {
    return !B_OrdD_idictD___eq__(wit, a, b);
}

export fn B_OrdD_idictD___lt__(wit: *dict.OrdWitness, a: *Idict, b: *Idict) callconv(.c) bool {
    return a.numelements < b.numelements and impl.isPart(a, b, wit.value);
}

export fn B_OrdD_idictD___le__(wit: *dict.OrdWitness, a: *Idict, b: *Idict) callconv(.c) bool {
    return a.numelements <= b.numelements and impl.isPart(a, b, wit.value);
}

export fn B_OrdD_idictD___gt__(wit: *dict.OrdWitness, a: *Idict, b: *Idict) callconv(.c) bool {
    return B_OrdD_idictD___lt__(wit, b, a);
}

export fn B_OrdD_idictD___ge__(wit: *dict.OrdWitness, a: *Idict, b: *Idict) callconv(.c) bool {
    return B_OrdD_idictD___le__(wit, b, a);
}

export fn B_BoolD_idictD___bool__(_: *anyopaque, d: *Idict) callconv(.c) bool {
    return d.numelements > 0;
}

export fn B_ShowD_idictD___str__(wit: *dict.ShowWitness, d: *Idict) callconv(.c) *Str {
    return B_idict_str(d, wit.key, wit.value);
}

export fn B_ShowD_idictD___repr__(wit: *dict.ShowWitness, d: *Idict) callconv(.c) *Str {
    return B_idict_str(d, wit.key, wit.value);
}
