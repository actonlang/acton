// The set: what generated code, the C runtime and the protocols call.
// slot_table.zig has its hash table, and iset.zig the immutable set.
//
// Two sets of one type hash an element alike, so an operation on two sets
// hashes none of their elements again.

const std = @import("std");
const common = @import("common.zig");
const hash_table = @import("hash_table.zig");
const slot_table = @import("slot_table.zig");
const dict = @import("dict.zig");
const int = @import("int.zig");
const iset = @import("iset.zig");
const registration = @import("registration.zig");
const wbar = @import("../rts/wbar.zig");

const Word = common.Word;
const Class = common.Class;
const Str = common.Str;
const Hashable = common.Hashable;
const Iterable = common.Iterable;
const Iterator = common.Iterator;
const List = common.List;
const ListBase = common.Opaque("struct B_list_base");
const NoneType = common.Opaque("struct B_NoneType");
const Show = common.Show;
const State = common.State;
const Row = common.Row;
const Slots = slot_table.Slots;
const Element = slot_table.Element;
const Table = slot_table.Table;
const hashOf = hash_table.hashOf;
const Iset = iset.Iset;

const class_id = registration.id("SET_ID");

// struct B_set
pub const Set = extern struct {
    class: *Class,
    val: Slots,

    pub const c_name = "struct B_set";
    pub const c_fields = .{ .val = "" };

    fn new(hashwit: *Hashable, wit: ?*Iterable, iterable: Word) callconv(.c) *Set {
        return Set.of(collected(hashwit, wit, iterable));
    }

    // A new set that holds s
    fn of(s: Slots) *Set {
        return common.new(Set{ .class = &c.B_setG_methods, .val = s });
    }

    pub fn __init__(s: *Set, hashwit: *Hashable, wit: ?*Iterable, iterable: Word) callconv(.c) ?*NoneType {
        const from = collected(hashwit, wit, iterable);
        wbar.store(&s.val.hashwit, hashwit);
        s.val.numelements = from.numelements;
        s.val.fill = from.fill;
        s.val.mask = from.mask;
        wbar.store(&s.val.table, from.table);
        return null;
    }

    pub fn __serialize__(s: *Set, state: *State) callconv(.c) void {
        if (!dict.serializedBefore(s, class_id, state)) serializeSlots(&s.val, class_id, state);
    }

    pub fn __deserialize__(restored: ?*Set, state: *State) callconv(.c) *Set {
        const row = state.takeRow();
        if (dict.restoredBefore(row, state)) |x| return @ptrCast(@alignCast(x));
        const s = restored orelse common.cleared(Set, common.kindOf(Set), &c.B_setG_methods);
        s.class = &c.B_setG_methods;
        dict.register(s, state);
        deserializeSlots(&s.val, row, state);
        return s;
    }

    // What generated code calls for a set without a witness

    // An empty set with a table that has room for n elements
    fn sized(hashwit: *Hashable, n: usize) callconv(.c) *Set {
        return of(.sized(hashwit, n));
    }

    fn iter(s: *Set) callconv(.c) *Iterator {
        return @ptrCast(IteratorD_set.new(s));
    }

    fn @"bool"(s: *Set) callconv(.c) bool {
        return s.val.numelements > 0;
    }

    fn contains(s: *Set, x: Word) callconv(.c) bool {
        return s.val.lookup(x) != null;
    }

    fn add(s: *Set, x: Word) callconv(.c) ?*NoneType {
        s.val.add(hashOf(s.val.hashwit, x), x);
        return null;
    }

    fn discard(s: *Set, x: Word) callconv(.c) ?*NoneType {
        _ = s.val.discard(hashOf(s.val.hashwit, x), x);
        return null;
    }

    fn pop(s: *Set) callconv(.c) Word {
        if (s.val.numelements == 0) common.raise(&c.B_ValueErrorG_methods, "pop from an empty set");
        return s.val.pop();
    }

    fn update(s: *Set, wit: *Iterable, other: Word) callconv(.c) ?*NoneType {
        if (other == @as(Word, s)) return null;
        const it = wit.iter(other);
        while (it.next()) |x| _ = s.add(x);
        return null;
    }

    fn eq(a: *Set, b: *Set) callconv(.c) bool {
        return a == b or a.val.equal(&b.val);
    }

    fn gt(a: *Set, b: *Set) callconv(.c) bool {
        return a.val.numelements > b.val.numelements and b.val.isPart(&a.val);
    }

    fn ge(a: *Set, b: *Set) callconv(.c) bool {
        return a == b or (a.val.numelements >= b.val.numelements and b.val.isPart(&a.val));
    }

    fn isdisjoint(a: *Set, b: *Set) callconv(.c) bool {
        return a.val.isApart(&b.val);
    }

    fn ior(a: *Set, b: *Set) callconv(.c) *Set {
        a.val.addAll(&b.val);
        return a;
    }

    fn iand(a: *Set, b: *Set) callconv(.c) *Set {
        a.val.keepAll(&b.val);
        return a;
    }

    fn isub(a: *Set, b: *Set) callconv(.c) *Set {
        a.val.discardAll(&b.val);
        return a;
    }

    fn ixor(a: *Set, b: *Set) callconv(.c) *Set {
        a.val.toggleAll(&b.val);
        return a;
    }

    fn @"or"(a: *Set, b: *Set) callconv(.c) *Set {
        if (b.val.numelements > a.val.numelements) return b.@"or"(a);
        return of(a.val.copied(0)).ior(b);
    }

    fn @"and"(a: *Set, b: *Set) callconv(.c) *Set {
        return of(a.val.both(&b.val));
    }

    fn sub(a: *Set, b: *Set) callconv(.c) *Set {
        return of(a.val.copied(0)).isub(b);
    }

    fn xor(a: *Set, b: *Set) callconv(.c) *Set {
        if (b.val.numelements > a.val.numelements) return b.xor(a);
        return of(a.val.copied(0)).ixor(b);
    }

    fn text(s: *Set, elements: *Show) callconv(.c) *Str {
        return textOf(&s.val, elements);
    }
};

// struct B_IteratorD_set
pub const IteratorD_set = extern struct {
    class: *const Methods = &methods,
    src: ?*Set,
    // The slot to go on at. Slot 0 has no element
    nxt: u64 = 1,

    pub const c_name = "struct B_IteratorD_set";

    const Methods = common.IteratorClass(IteratorD_set, Set);

    fn new(s: *Set) *IteratorD_set {
        return common.new(IteratorD_set{ .src = s });
    }

    fn __init__(it: *IteratorD_set, s: *Set) callconv(.c) void {
        it.src = s;
        it.nxt = 1;
    }

    fn __next__(it: *IteratorD_set, out: *Word) callconv(.c) bool {
        const s = &it.src.?.val;
        var i = it.nxt;
        while (i <= s.mask) {
            const e = &s.table.?.entries()[i];
            i += 1;
            if (e.isDeleted()) continue;
            it.nxt = i;
            out.* = e.key;
            return true;
        }
        return false;
    }

    fn __serialize__(it: *IteratorD_set, state: *State) callconv(.c) void {
        common.stepSerialize(it.src, state);
        common.stepSerialize(int.boxed(it.nxt), state);
    }

    fn __deserialize__(restored: ?*IteratorD_set, state: *State) callconv(.c) *IteratorD_set {
        const it = restored orelse it: {
            const it = common.cleared(IteratorD_set, common.kindOf(IteratorD_set), &methods);
            dict.register(it, state);
            break :it it;
        };
        const s: *Set = @ptrCast(@alignCast(common.stepDeserialize(state).?));
        if (s.class != &c.B_setG_methods and s.class != &c.B_isetG_methods)
            common.raise(&c.B_ValueErrorG_methods, "set iterator source is not a set");
        wbar.store(&it.src, s);
        it.nxt = @max(1, @as(u64, @bitCast(dict.unboxed(state).val)));
        return it;
    }

    var methods: Methods = .{
        .class = .{ .name = "B_IteratorD_set", .descriptor = common.descriptor(IteratorD_set), .superclass = &c.B_IteratorG_methods },
        .__init__ = &__init__,
        .__serialize__ = &__serialize__,
        .__deserialize__ = &__deserialize__,
        .__next__ = &__next__,
    };
};

// struct B_SetD_set
const SetD_set = extern struct {
    class: *Class,
    parents: [6]*anyopaque,
    element: *Hashable,

    pub const c_name = "struct B_SetD_set";
    pub const c_fields = .{
        .parents = [_][]const u8{ "W_EqD_AD_Container", "W_EqD_AD_ISet", "W_Ord", "W_Logical", "W_Minus", "W_EqD_AD_Set" },
        .element = "W_HashableD_AD_SetD_set",
    };

    pub fn __iter__(_: ?*SetD_set, s: *Set) callconv(.c) *Iterator {
        return s.iter();
    }

    pub fn __fromiter__(wit: *SetD_set, iterable_wit: ?*Iterable, iterable: Word) callconv(.c) *Set {
        return Set.new(wit.element, iterable_wit, iterable);
    }

    pub fn __len__(_: ?*SetD_set, s: *Set) callconv(.c) i64 {
        return s.val.numelements;
    }

    pub fn __contains__(_: ?*SetD_set, s: *Set, x: Word) callconv(.c) bool {
        return s.contains(x);
    }

    pub fn __containsnot__(_: ?*SetD_set, s: *Set, x: Word) callconv(.c) bool {
        return !s.contains(x);
    }

    pub fn isdisjoint(_: ?*SetD_set, a: *Set, b: *Set) callconv(.c) bool {
        return a.isdisjoint(b);
    }

    pub fn add(_: ?*SetD_set, s: *Set, x: Word) callconv(.c) ?*NoneType {
        return s.add(x);
    }

    pub fn discard(_: ?*SetD_set, s: *Set, x: Word) callconv(.c) ?*NoneType {
        return s.discard(x);
    }

    pub fn pop(_: ?*SetD_set, s: *Set) callconv(.c) Word {
        return s.pop();
    }

    pub fn update(_: ?*SetD_set, s: *Set, wit: *Iterable, other: Word) callconv(.c) ?*NoneType {
        return s.update(wit, other);
    }
};

const OrdD_SetD_set = opaque {
    pub const c_name = "struct B_OrdD_SetD_set";

    pub fn __eq__(_: ?*OrdD_SetD_set, a: *Set, b: *Set) callconv(.c) bool {
        return a.eq(b);
    }

    pub fn __ne__(_: ?*OrdD_SetD_set, a: *Set, b: *Set) callconv(.c) bool {
        return !a.eq(b);
    }

    pub fn __lt__(_: ?*OrdD_SetD_set, a: *Set, b: *Set) callconv(.c) bool {
        return b.gt(a);
    }

    pub fn __le__(_: ?*OrdD_SetD_set, a: *Set, b: *Set) callconv(.c) bool {
        return b.ge(a);
    }

    pub fn __gt__(_: ?*OrdD_SetD_set, a: *Set, b: *Set) callconv(.c) bool {
        return a.gt(b);
    }

    pub fn __ge__(_: ?*OrdD_SetD_set, a: *Set, b: *Set) callconv(.c) bool {
        return a.ge(b);
    }
};

const MinusD_SetD_set = opaque {
    pub const c_name = "struct B_MinusD_SetD_set";

    pub fn __sub__(_: ?*MinusD_SetD_set, a: *Set, b: *Set) callconv(.c) *Set {
        return a.sub(b);
    }

    pub fn __isub__(_: ?*MinusD_SetD_set, a: *Set, b: *Set) callconv(.c) *Set {
        return a.isub(b);
    }
};

const LogicalD_SetD_set = opaque {
    pub const c_name = "struct B_LogicalD_SetD_set";

    pub fn __and__(_: ?*LogicalD_SetD_set, a: *Set, b: *Set) callconv(.c) *Set {
        return a.@"and"(b);
    }

    pub fn __or__(_: ?*LogicalD_SetD_set, a: *Set, b: *Set) callconv(.c) *Set {
        return a.@"or"(b);
    }

    pub fn __xor__(_: ?*LogicalD_SetD_set, a: *Set, b: *Set) callconv(.c) *Set {
        return a.xor(b);
    }

    pub fn __iand__(_: ?*LogicalD_SetD_set, a: *Set, b: *Set) callconv(.c) *Set {
        return a.iand(b);
    }

    pub fn __ior__(_: ?*LogicalD_SetD_set, a: *Set, b: *Set) callconv(.c) *Set {
        return a.ior(b);
    }

    pub fn __ixor__(_: ?*LogicalD_SetD_set, a: *Set, b: *Set) callconv(.c) *Set {
        return a.ixor(b);
    }
};

const BoolD_set = opaque {
    pub const c_name = "struct B_BoolD_set";

    pub fn __bool__(_: ?*BoolD_set, s: *Set) callconv(.c) bool {
        return s.bool();
    }
};

// struct B_ShowD_set
const ShowD_set = extern struct {
    class: *Class,
    hash: *Hashable,
    element: *Show,

    pub const c_name = "struct B_ShowD_set";
    pub const c_fields = .{ .hash = "W_HashableD_AD_ShowD_set", .element = "W_ShowD_AD_ShowD_set" };

    pub fn __str__(wit: *ShowD_set, s: *Set) callconv(.c) *Str {
        return s.text(wit.element);
    }

    pub fn __repr__(wit: *ShowD_set, s: *Set) callconv(.c) *Str {
        return s.text(wit.element);
    }
};

// What set and iset share /////////////////////////////////////////////////////

// The elements of iterable in a flat set of their own
pub fn collected(hashwit: *Hashable, iterable_wit: ?*Iterable, iterable: Word) Slots {
    var s: Slots = .{ .hashwit = hashwit };
    const wit = iterable_wit orelse return s;
    const x = iterable orelse return s;
    if (Iset.view(hashwit, x)) |from| return Iset.ops.copy(from, 0);
    const it = wit.iter(x);
    while (it.next()) |elem| s.add(hashOf(hashwit, elem), elem);
    return s;
}

// The text of a flat set: "{element, ...}"
pub fn textOf(s: *const Slots, elements: *Show) *Str {
    const parts = c.B_listD_new(s.numelements);
    for (s.entries()) |*e| {
        if (!e.isDeleted()) _ = c.B_list_base_append(@ptrCast(parts), elements.repr(e.key));
    }
    return c.B_strD_join_par('{', parts, '}');
}

// The row of a set holds its counts, the mask and the slot where pop() goes on.
// The rows of the Hashable witness and of every slot follow, a hash and an
// element each. Slot 0 is written as a deleted entry, with this hash.
const deleted_hash = std.math.maxInt(u64);

pub fn serializeSlots(s: *const Slots, id: c_int, state: *State) void {
    const row = c.@"$add_header"(id, 4, state);
    const blob: [*]u64 = @ptrCast(row.blob());
    blob[0] = @bitCast(s.numelements);
    blob[1] = @bitCast(s.fill);
    blob[2] = s.mask;
    blob[3] = if (s.table) |t| t.pop_from else 0;
    common.stepSerialize(s.hashwit, state);
    const t = s.table orelse return;
    for (t.entries()[0 .. s.mask + 1], 0..) |*e, i| {
        const in_use = i != 0 and !e.isDeleted();
        const hash: u64 = if (in_use) e.hash else if (i != 0 and e.key == null) 0 else deleted_hash;
        common.stepSerialize(int.boxed(hash), state);
        common.stepSerialize(if (in_use) e.key else null, state);
    }
}

pub fn deserializeSlots(s: *Slots, row: *Row, state: *State) void {
    wbar.store(&s.hashwit, @ptrCast(@alignCast(common.stepDeserialize(state).?)));
    const blob: [*]const u64 = @ptrCast(row.blob());
    s.numelements = @bitCast(blob[0]);
    s.fill = @bitCast(blob[1]);
    s.mask = blob[2];
    if (s.mask == 0) {
        s.table = null;
        return;
    }
    // The table is filled while only a local holds it, then stored into s,
    // which the --db restore may have allocated in an earlier pass
    const t = Table.restored(s.mask) orelse
        common.raise(&c.B_ValueErrorG_methods, "invalid serialized set");
    t.pop_from = blob[3];
    var first: ?Element = null;
    for (t.entries()[0 .. s.mask + 1], 0..) |*e, i| {
        const hash: u64 = @bitCast(dict.unboxed(state).val);
        const key = common.stepDeserialize(state);
        const entry: Element = if (key == null and hash == deleted_hash) .none else .{ .key = key, .hash = hash };
        // An element in slot 0, of a set that was serialized when that slot
        // could hold one, goes in after the others
        if (i != 0) e.* = entry else if (!entry.isDeleted()) first = entry;
    }
    if (first) |e| t.put(s.mask, e);
    wbar.store(&s.table, t);
}

// The classes of the tables //////////////////////////////////////////////////

var table_classes: [64]hash_table.TableClass = Table.classes("set table");

// Called by $register_builtin
fn registerTables() callconv(.c) void {
    hash_table.registerScan(Table, &table_classes);
}

// What this file uses of C
pub const c = struct {
    pub extern var B_setG_methods: Class;
    pub extern var B_isetG_methods: Class;
    pub extern var B_IteratorG_methods: Class;
    pub extern var B_ValueErrorG_methods: Class;

    pub extern fn B_listD_new(capacity: i64) *List;
    pub extern fn B_list_base_append(list: *ListBase, x: Word) ?*NoneType;
    pub extern fn B_strD_join_par(left: c_char, elems: *List, right: c_char) *Str;
    pub extern fn @"$add_header"(id: c_int, blob_size: i64, state: *State) *Row;
};

// What this file exports
pub const c_exports = .{
    .{ "B_set_tableG_classes", &table_classes },
    .{ "B_set_register_tables", &registerTables },
    .{ "B_setG_new", &Set.new },
    .{ "B_setD_", Set },
    .{ "B_set_sized", &Set.sized },
    .{ "B_set_iter", &Set.iter },
    .{ "B_set_bool", &Set.bool },
    .{ "B_set_contains", &Set.contains },
    .{ "B_set_add", &Set.add },
    .{ "B_set_discard", &Set.discard },
    .{ "B_set_pop", &Set.pop },
    .{ "B_set_update", &Set.update },
    .{ "B_set_eq", &Set.eq },
    .{ "B_set_gt", &Set.gt },
    .{ "B_set_ge", &Set.ge },
    .{ "B_set_isdisjoint", &Set.isdisjoint },
    .{ "B_set_ior", &Set.ior },
    .{ "B_set_iand", &Set.iand },
    .{ "B_set_isub", &Set.isub },
    .{ "B_set_ixor", &Set.ixor },
    .{ "B_set_or", &Set.@"or" },
    .{ "B_set_and", &Set.@"and" },
    .{ "B_set_sub", &Set.sub },
    .{ "B_set_xor", &Set.xor },
    .{ "B_set_str", &Set.text },
    .{ "B_IteratorD_setG_methods", &IteratorD_set.methods },
    .{ "B_SetD_setD_", SetD_set },
    .{ "B_OrdD_SetD_setD_", OrdD_SetD_set },
    .{ "B_MinusD_SetD_setD_", MinusD_SetD_set },
    .{ "B_LogicalD_SetD_setD_", LogicalD_SetD_set },
    .{ "B_BoolD_setD_", BoolD_set },
    .{ "B_ShowD_setD_", ShowD_set },
};

comptime {
    common.exportAll(@This());
}
