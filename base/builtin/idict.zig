// The immutable dict: what generated code, the C runtime and the protocols
// call. hash_table.zig has the table of a flat one, and hash_tree.zig the
// other form and the operations.

const std = @import("std");
const common = @import("common.zig");
const hash_table = @import("hash_table.zig");
const hash_tree = @import("hash_tree.zig");
const dict = @import("dict.zig");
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
const List = common.List;
const NoneType = common.Opaque("struct B_NoneType");
const Show = common.Show;
const State = common.State;
const Tuple = common.Tuple;
const Dict = dict.Dict;
const Map = hash_table.Map(hash_table.KeyValue);

const class_id = registration.id("IDICT_ID");

// struct B_idict
pub const Idict = extern struct {
    class: *Class,
    val: Map,

    pub const c_name = "struct B_idict";
    pub const c_fields = .{ .val = "" };

    // The operations, for both forms
    pub const ops = hash_tree.Values(Idict, "idict", &c.B_idictG_methods);
    pub const Iter = ops.Iter;
    const Draft = Map.Draft;

    fn new(hashwit: *Hashable, iterable_wit: ?*Iterable, iterable: Word) callconv(.c) *Idict {
        const wit = iterable_wit orelse return ops.newValue(.{ .hashwit = hashwit });
        const x = iterable orelse return ops.newValue(.{ .hashwit = hashwit });
        var source: Idict = undefined;
        if (itemsSource(hashwit, x, &source)) return ops.newValue(ops.copy(&source, 0));
        var w: Draft = .empty(hashwit);
        if (wit == &c.B_CollectionD_SequenceD_listG_instance) {
            const list: *List = @ptrCast(@alignCast(x));
            const n: usize = @intCast(list.length);
            for (0..n) |i| putPair(&w, list.data.?[i], n - i);
        } else {
            const it = wit.iter(x);
            while (it.next()) |item| putPair(&w, item, @intCast(w.d.numelements + 1));
        }
        return ops.newValue(w.d);
    }

    fn putPair(w: *Draft, item: Word, room: usize) void {
        const kv = @as(*Tuple, @ptrCast(@alignCast(item.?))).components();
        w.put(.{ .hash = 0, .key = kv[0], .value = kv[1] }, room);
    }

    pub fn __init__(self: *Idict, hashwit: *Hashable, wit: ?*Iterable, iterable: Word) callconv(.c) ?*NoneType {
        const d = new(hashwit, wit, iterable);
        self.val.hashwit = d.val.hashwit;
        self.val.numelements = d.val.numelements;
        self.val.table = d.val.table;
        return null;
    }

    // An idict is restored flat
    pub fn __serialize__(d: *Idict, state: *State) callconv(.c) void {
        const f = ops.flat(d, 0);
        dict.serializeMap(&f, class_id, state);
    }

    pub fn __deserialize__(restored: ?*Idict, state: *State) callconv(.c) *Idict {
        const d = dict.restoredValue(Idict, &c.B_idictG_methods, restored, state);
        dict.deserializeMap(&d.val, state.takeRow(), state, false);
        return d;
    }

    // What generated code calls for an idict without a witness

    fn @"bool"(d: *Idict) callconv(.c) bool {
        return d.val.numelements > 0;
    }

    fn contains(d: *Idict, key: Word) callconv(.c) bool {
        return ops.lookup(d, key) != null;
    }

    fn get(d: *Idict, key: Word, default: Word) callconv(.c) Word {
        return (ops.lookup(d, key) orelse return default).value;
    }

    fn getitem(d: *Idict, key: Word, show_key: *Show) callconv(.c) Word {
        return (ops.lookup(d, key) orelse dict.raiseKeyError(d.val.numelements, show_key, key)).value;
    }

    fn @"or"(a: *Idict, b: *Idict) callconv(.c) *Idict {
        return ops.either(a, b);
    }

    fn @"and"(a: *Idict, b: *Idict) callconv(.c) *Idict {
        return ops.both(a, b);
    }

    fn sub(a: *Idict, b: *Idict) callconv(.c) *Idict {
        return ops.without(a, b);
    }

    fn xor(a: *Idict, b: *Idict) callconv(.c) *Idict {
        return ops.oneOf(a, b);
    }

    fn keys(d: *Idict) callconv(.c) *Iterator {
        return @ptrCast(Iter.new(&IteratorD_idict_keys, d));
    }

    fn values(d: *Idict) callconv(.c) *Iterator {
        return @ptrCast(Iter.new(&IteratorD_idict_values, d));
    }

    fn items(d: *Idict) callconv(.c) *Iterator {
        return @ptrCast(Iter.new(&IteratorD_idict_items, d));
    }

    fn text(d: *Idict, show_key: *Show, show_value: *Show) callconv(.c) *Str {
        const f = ops.flat(d, 0);
        return c.@"$FORMAT_len"("idict(%s)", 9, dict.textOf(&f, show_key, show_value));
    }
};

var IteratorD_idict_keys: common.IteratorClass(Idict.Iter, Idict) =
    iteratorClass(Idict, &IteratorD_idict_keys, "B_IteratorD_idict_keys", &serializeIter, dict.readKey);
var IteratorD_idict_values: common.IteratorClass(Idict.Iter, Idict) =
    iteratorClass(Idict, &IteratorD_idict_values, "B_IteratorD_idict_values", &serializeIter, dict.readValue);
var IteratorD_idict_items: common.IteratorClass(Idict.Iter, Idict) =
    iteratorClass(Idict, &IteratorD_idict_items, "B_IteratorD_idict_items", &serializeIter, dict.readItem);

fn startIter(it: *Idict.Iter, src: *Idict) callconv(.c) void {
    it.start(src);
}

// The table that src is restored with holds the entries of an idict with
// changes without the deleted ones, so the next position is the number of
// entries before it. A flat idict keeps its positions.
fn serializeIter(it: *Idict.Iter, state: *State) callconv(.c) void {
    var nxt = it.nxt;
    if (it.src.val.isChanged()) {
        var all: Idict.Iter = undefined;
        all.start(it.src);
        nxt = 0;
        while (all.next() != null and all.nxt <= it.nxt) nxt += 1;
    }
    common.stepSerialize(it.src, state);
    common.stepSerialize(int.boxed(nxt), state);
}

// The contents of class, the class struct of the iterators over a Value, an
// Idict or an Iset, that give read of each entry
pub fn iteratorClass(
    comptime Value: type,
    comptime class: *const common.IteratorClass(Value.Iter, Value),
    comptime name: [:0]const u8,
    comptime serialize: *const fn (*Value.Iter, *State) callconv(.c) void,
    comptime read: anytype,
) common.IteratorClass(Value.Iter, Value) {
    const own = struct {
        fn init(it: *Value.Iter, src: *Value) callconv(.c) void {
            it.start(src);
        }

        fn deserialize(restored: ?*Value.Iter, state: *State) callconv(.c) *Value.Iter {
            const it = restored orelse it: {
                const it = common.cleared(Value.Iter, common.kindOf(Value.Iter), class);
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
        .class = .{ .name = name, .descriptor = common.descriptor(Value.Iter), .superclass = &c.B_IteratorG_methods },
        .__init__ = &own.init,
        .__serialize__ = serialize,
        .__deserialize__ = &own.deserialize,
        .__next__ = &Value.Iter.Next(read).next,
    };
}

// If iterable is an iterator over all the items of a dict or an idict that
// hashes its keys as wit does, the idict it reads, or a flat one with the
// entries of the dict, in source. The iterator is then at its end.
pub fn itemsSource(wit: *Hashable, iterable: *anyopaque, source: *Idict) bool {
    const start: **const anyopaque = @ptrCast(@alignCast(iterable));
    if (start.* == @as(*const anyopaque, &dict.IteratorD_dict_items.methods)) {
        const it: *dict.IteratorD_dict_items = @ptrCast(start);
        if (it.nxt != 0 or !hash_table.sameHashing(wit, it.data.?.val.hashwit)) return false;
        source.val = dict.boxedMap(it.data.?);
        if (it.data.?.val.table) |t| it.nxt = @intCast(t.nentries);
    } else if (start.* == @as(*const anyopaque, &IteratorD_idict_items)) {
        const it: *Idict.Iter = @ptrCast(start);
        if (it.nxt != 0 or !hash_table.sameHashing(wit, it.src.val.hashwit)) return false;
        source.* = it.src.*;
        it.nxt = it.end;
    } else {
        return false;
    }
    source.class = &c.B_idictG_methods;
    source.val.hashwit = wit;
    return true;
}

// A table with the entries of d, which has some, and with room for more. It is
// no Idict, whose place on the stack could keep the table alive after its last
// use.
pub fn tableOf(d: *const Idict, room: usize) *hash_table.Table(hash_table.KeyValue) {
    if (d.val.isChanged()) return Idict.ops.flat(d, room).table.?;
    return .rebuilt(&d.val, hash_table.sizeFor(d.val.len() + room, hash_table.init_size));
}

const FreezeD_dict = opaque {
    pub const c_name = "struct B_FreezeD_dict";

    // A flat idict with the entries of d in a table of its own
    pub fn freeze(_: ?*FreezeD_dict, d: *Dict) callconv(.c) *Idict {
        const view: Idict = .{ .class = &c.B_idictG_methods, .val = dict.boxedMap(d) };
        if (view.val.table != d.val.table) return Idict.ops.newValue(view.val);
        return Idict.ops.newValue(Idict.ops.copy(&view, 0));
    }
};

// The start of struct B_IMappingD_idict
const IMappingD_idict = extern struct {
    class: *Class,
    parents: [4]*anyopaque,
    key: *Hashable,

    pub const c_start = "struct B_IMappingD_idict";
    pub const c_fields = .{
        .parents = [_][]const u8{ "W_EqD_AD_Container", "W_EqD_AD_IMapping", "W_ShowD_AD_IMapping", "W_IIndexed" },
        .key = "W_HashableD_AD_IMappingD_idict",
    };

    pub fn __iter__(_: ?*IMappingD_idict, d: *Idict) callconv(.c) *Iterator {
        return d.keys();
    }

    pub fn __fromiter__(wit: *IMappingD_idict, iterable_wit: ?*Iterable, iterable: Word) callconv(.c) *Idict {
        return Idict.new(wit.key, iterable_wit, iterable);
    }

    pub fn __len__(_: ?*IMappingD_idict, d: *Idict) callconv(.c) i64 {
        return d.val.numelements;
    }

    pub fn __contains__(_: ?*IMappingD_idict, d: *Idict, key: Word) callconv(.c) bool {
        return d.contains(key);
    }

    pub fn __containsnot__(_: ?*IMappingD_idict, d: *Idict, key: Word) callconv(.c) bool {
        return !d.contains(key);
    }

    pub fn get(_: ?*IMappingD_idict, d: *Idict, key: Word) callconv(.c) Word {
        return d.get(key, null);
    }

    pub fn get_def(_: ?*IMappingD_idict, d: *Idict, key: Word, default: Word) callconv(.c) Word {
        return d.get(key, default);
    }

    pub fn keys(_: ?*IMappingD_idict, d: *Idict) callconv(.c) *Iterator {
        return d.keys();
    }

    pub fn values(_: ?*IMappingD_idict, d: *Idict) callconv(.c) *Iterator {
        return d.values();
    }

    pub fn items(_: ?*IMappingD_idict, d: *Idict) callconv(.c) *Iterator {
        return d.items();
    }
};

// The start of struct B_IIndexedD_IMappingD_idict
const IIndexedD_IMappingD_idict = extern struct {
    class: *Class,
    key_eq: *Eq,
    key_show: *Show,

    pub const c_start = "struct B_IIndexedD_IMappingD_idict";
    pub const c_fields = .{ .key_eq = "W_EqD_AD_IIndexed", .key_show = "W_ShowD_AD_IIndexed" };

    pub fn __getitem__(wit: *IIndexedD_IMappingD_idict, d: *Idict, key: Word) callconv(.c) Word {
        return d.getitem(key, wit.key_show);
    }
};

const LogicalD_idict = opaque {
    pub const c_name = "struct B_LogicalD_idict";

    pub fn __and__(_: ?*LogicalD_idict, a: *Idict, b: *Idict) callconv(.c) *Idict {
        return a.@"and"(b);
    }

    pub fn __or__(_: ?*LogicalD_idict, a: *Idict, b: *Idict) callconv(.c) *Idict {
        return a.@"or"(b);
    }

    pub fn __xor__(_: ?*LogicalD_idict, a: *Idict, b: *Idict) callconv(.c) *Idict {
        return a.xor(b);
    }
};

const MinusD_idict = opaque {
    pub const c_name = "struct B_MinusD_idict";

    pub fn __sub__(_: ?*MinusD_idict, a: *Idict, b: *Idict) callconv(.c) *Idict {
        return a.sub(b);
    }
};

// struct B_OrdD_idict
const OrdD_idict = extern struct {
    class: *Class,
    key: *Hashable,
    value: *Eq,

    pub const c_name = "struct B_OrdD_idict";
    pub const c_fields = .{ .key = "W_HashableD_AD_OrdD_idict", .value = "W_EqD_BD_OrdD_idict" };

    pub fn __eq__(wit: *OrdD_idict, a: *Idict, b: *Idict) callconv(.c) bool {
        return a == b or (a.val.numelements == b.val.numelements and Idict.ops.isPart(a, b, wit.value));
    }

    pub fn __ne__(wit: *OrdD_idict, a: *Idict, b: *Idict) callconv(.c) bool {
        return !wit.__eq__(a, b);
    }

    pub fn __lt__(wit: *OrdD_idict, a: *Idict, b: *Idict) callconv(.c) bool {
        return a.val.numelements < b.val.numelements and Idict.ops.isPart(a, b, wit.value);
    }

    pub fn __le__(wit: *OrdD_idict, a: *Idict, b: *Idict) callconv(.c) bool {
        return a.val.numelements <= b.val.numelements and Idict.ops.isPart(a, b, wit.value);
    }

    pub fn __gt__(wit: *OrdD_idict, a: *Idict, b: *Idict) callconv(.c) bool {
        return wit.__lt__(b, a);
    }

    pub fn __ge__(wit: *OrdD_idict, a: *Idict, b: *Idict) callconv(.c) bool {
        return wit.__le__(b, a);
    }
};

const BoolD_idict = opaque {
    pub const c_name = "struct B_BoolD_idict";

    pub fn __bool__(_: ?*BoolD_idict, d: *Idict) callconv(.c) bool {
        return d.bool();
    }
};

// struct B_ShowD_idict
const ShowD_idict = extern struct {
    class: *Class,
    hash: *Hashable,
    key: *Show,
    value: *Show,

    pub const c_name = "struct B_ShowD_idict";
    pub const c_fields = .{
        .hash = "W_HashableD_AD_ShowD_idict",
        .key = "W_ShowD_AD_ShowD_idict",
        .value = "W_ShowD_BD_ShowD_idict",
    };

    pub fn __str__(wit: *ShowD_idict, d: *Idict) callconv(.c) *Str {
        return d.text(wit.key, wit.value);
    }

    pub fn __repr__(wit: *ShowD_idict, d: *Idict) callconv(.c) *Str {
        return d.text(wit.key, wit.value);
    }
};

// What this file uses of C
pub const c = struct {
    pub extern var B_idictG_methods: Class;
    pub extern var B_IteratorG_methods: Class;
    pub extern var B_CollectionD_SequenceD_listG_instance: Iterable;

    pub extern fn @"$FORMAT_len"(format: [*:0]const u8, nbytes: i64, ...) *Str;
};

// What this file exports
pub const c_exports = .{
    .{ "B_idictG_new", &Idict.new },
    .{ "B_idictD_", Idict },
    .{ "B_idict_bool", &Idict.bool },
    .{ "B_idict_contains", &Idict.contains },
    .{ "B_idict_get", &Idict.get },
    .{ "B_idict_getitem", &Idict.getitem },
    .{ "B_idict_or", &Idict.@"or" },
    .{ "B_idict_and", &Idict.@"and" },
    .{ "B_idict_sub", &Idict.sub },
    .{ "B_idict_xor", &Idict.xor },
    .{ "B_idict_keys", &Idict.keys },
    .{ "B_idict_values", &Idict.values },
    .{ "B_idict_items", &Idict.items },
    .{ "B_idict_str", &Idict.text },
    .{ "B_IteratorD_idict_keysG_methods", &IteratorD_idict_keys },
    .{ "B_IteratorD_idict_valuesG_methods", &IteratorD_idict_values },
    .{ "B_IteratorD_idict_itemsG_methods", &IteratorD_idict_items },
    .{ "B_idict_iter_start", &startIter },
    .{ "B_FreezeD_dictD_", FreezeD_dict },
    .{ "B_IMappingD_idictD_", IMappingD_idict },
    .{ "B_IIndexedD_IMappingD_idictD_", IIndexedD_IMappingD_idict },
    .{ "B_LogicalD_idictD_", LogicalD_idict },
    .{ "B_MinusD_idictD_", MinusD_idict },
    .{ "B_OrdD_idictD_", OrdD_idict },
    .{ "B_BoolD_idictD_", BoolD_idict },
    .{ "B_ShowD_idictD_", ShowD_idict },
};

comptime {
    common.exportAll(@This());
}
