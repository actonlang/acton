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
const Row = common.Row;
const Element = slot_table.Element;
const Table = slot_table.Table;
const Set = slot_table.Set;
const hashOf = hash_table.hashOf;

// SET_ID in registration.h
const class_id = 9;

extern var B_setG_methods: Class;
extern var B_isetG_methods: Class;
extern var B_IteratorG_methods: Class;
extern var B_ValueErrorG_methods: Class;

extern fn B_listD_new(capacity: i64) *List;
extern fn B_list_base_append(list: *List, x: Word) Word;
extern fn B_strD_join_par(left: u8, elems: *List, right: u8) *Str;
extern fn @"$add_header"(id: c_int, blob_size: i64, state: *State) *Row;

var B_set_tableG_classes: [64]hash_table.TableClass = Table.classes("set table");

// Called by $register_builtin
fn B_set_register_tables() callconv(.c) void {
    hash_table.registerScan(&B_set_tableG_classes, &Table.scan);
}

// Changes /////////////////////////////////////////////////////////////////////

fn B_set_add(s: *Set, x: Word) callconv(.c) Word {
    s.add(hashOf(s.hashwit, x), x);
    return null;
}

fn B_set_discard(s: *Set, x: Word) callconv(.c) Word {
    _ = s.discard(hashOf(s.hashwit, x), x);
    return null;
}

fn B_set_pop(s: *Set) callconv(.c) Word {
    if (s.numelements == 0) common.raise(&B_ValueErrorG_methods, "pop from an empty set");
    return s.pop();
}

fn B_set_update(s: *Set, wit: *Iterable, other: Word) callconv(.c) Word {
    if (other == @as(Word, s)) return null;
    const it = wit.iter(other);
    while (it.next()) |x| _ = B_set_add(s, x);
    return null;
}

// The in-place operators walk the table of b, or the smaller of the two if the
// result allows either

pub fn B_set_ior(a: *Set, b: *Set) callconv(.c) *Set {
    if (a == b) return a;
    for (b.entries()) |*e| {
        if (!e.isDeleted()) a.add(e.hash, e.key);
    }
    return a;
}

// Delete the elements of s whose presence in other is in
fn deleteWhere(s: *Set, other: *const Set, in: bool) void {
    for (s.entries()) |*e| {
        if (!e.isDeleted() and (other.find(e.hash, e.key) != null) == in) s.delete(e);
    }
}

pub fn B_set_isub(a: *Set, b: *Set) callconv(.c) *Set {
    if (a == b) {
        a.clear();
    } else if (b.mask > a.mask) {
        deleteWhere(a, b, true);
    } else {
        for (b.entries()) |*e| {
            if (!e.isDeleted()) _ = a.discard(e.hash, e.key);
        }
    }
    return a;
}

fn B_set_iand(a: *Set, b: *Set) callconv(.c) *Set {
    if (a == b) return a;
    if (a.mask <= b.mask) {
        deleteWhere(a, b, false);
        return a;
    }
    // The elements of a, not those of b that equal them
    var res: Set = .{ .hashwit = a.hashwit };
    for (b.entries()) |*e| {
        if (e.isDeleted()) continue;
        const found = a.find(e.hash, e.key) orelse continue;
        res.add(found.hash, found.key);
    }
    a.numelements = res.numelements;
    a.fill = res.fill;
    a.mask = res.mask;
    wbar.store(&a.table, res.table);
    return a;
}

pub fn B_set_ixor(a: *Set, b: *Set) callconv(.c) *Set {
    if (a == b) {
        a.clear();
        return a;
    }
    for (b.entries()) |*e| {
        if (!e.isDeleted() and !a.discard(e.hash, e.key)) a.add(e.hash, e.key);
    }
    return a;
}

// New sets ////////////////////////////////////////////////////////////////////

// A set with the header s
fn new(s: Set) *Set {
    var v = s;
    v.class = &B_setG_methods;
    return common.new(v);
}

// The elements that two flat values have in common, in a flat set of their own.
// They are those of the operand with the smaller table.
pub fn both(a: *const Set, b: *const Set) Set {
    if (b.mask < a.mask) return both(b, a);
    var res: Set = .{ .hashwit = a.hashwit };
    for (a.entries()) |*e| {
        if (!e.isDeleted() and b.find(e.hash, e.key) != null) res.add(e.hash, e.key);
    }
    return res;
}

fn B_set_or(a: *Set, b: *Set) callconv(.c) *Set {
    if (b.numelements > a.numelements) return B_set_or(b, a);
    return B_set_ior(new(a.copied(0)), b);
}

fn B_set_and(a: *Set, b: *Set) callconv(.c) *Set {
    return new(both(a, b));
}

fn B_set_sub(a: *Set, b: *Set) callconv(.c) *Set {
    return B_set_isub(new(a.copied(0)), b);
}

fn B_set_xor(a: *Set, b: *Set) callconv(.c) *Set {
    if (b.numelements > a.numelements) return B_set_xor(b, a);
    return B_set_ixor(new(a.copied(0)), b);
}

// Construction ////////////////////////////////////////////////////////////////

// x as a set, if it is a set or an iset that hashes its elements as wit does
pub fn asSet(wit: *Hashable, x: *anyopaque) ?*Set {
    const s: *Set = @ptrCast(@alignCast(x));
    if (s.class != &B_setG_methods and s.class != &B_isetG_methods) return null;
    return if (hash_table.sameHashing(wit, s.hashwit)) s else null;
}

// The elements of iterable in a flat set of their own
pub fn collected(hashwit: *Hashable, iterable_wit: ?*Iterable, iterable: Word) Set {
    var s: Set = .{ .hashwit = hashwit };
    const wit = iterable_wit orelse return s;
    const x = iterable orelse return s;
    if (asSet(hashwit, x)) |from| return iset.impl.copy(from, 0);
    const it = wit.iter(x);
    while (it.next()) |elem| s.add(hashOf(hashwit, elem), elem);
    return s;
}

fn B_setG_new(hashwit: *Hashable, wit: ?*Iterable, iterable: Word) callconv(.c) *Set {
    return new(collected(hashwit, wit, iterable));
}

// An empty set with a table that has room for n elements
fn B_set_sized(hashwit: *Hashable, n: usize) callconv(.c) *Set {
    return new(.sized(hashwit, n));
}

fn B_setD___init__(s: *Set, hashwit: *Hashable, wit: ?*Iterable, iterable: Word) callconv(.c) Word {
    const from = collected(hashwit, wit, iterable);
    wbar.store(&s.hashwit, hashwit);
    s.numelements = from.numelements;
    s.fill = from.fill;
    s.mask = from.mask;
    wbar.store(&s.table, from.table);
    return null;
}

// Reads ///////////////////////////////////////////////////////////////////////

fn B_set_bool(s: *Set) callconv(.c) bool {
    return s.numelements > 0;
}

fn B_set_contains(s: *Set, x: Word) callconv(.c) bool {
    return s.lookup(x) != null;
}

// Comparisons of flat sets, for sets and isets

// Whether b has every element of a
pub fn isPart(a: *const Set, b: *const Set) bool {
    for (a.entries()) |*e| {
        if (!e.isDeleted() and b.find(e.hash, e.key) == null) return false;
    }
    return true;
}

pub fn equal(a: *const Set, b: *const Set) bool {
    if (a.numelements != b.numelements) return false;
    return if (b.mask > a.mask) isPart(a, b) else isPart(b, a);
}

pub fn isApart(a: *const Set, b: *const Set) bool {
    if (b.mask > a.mask) return isApart(b, a);
    for (b.entries()) |*e| {
        if (!e.isDeleted() and a.find(e.hash, e.key) != null) return false;
    }
    return true;
}

fn B_set_eq(a: *Set, b: *Set) callconv(.c) bool {
    return a == b or equal(a, b);
}

fn B_set_gt(a: *Set, b: *Set) callconv(.c) bool {
    return a.numelements > b.numelements and isPart(b, a);
}

fn B_set_ge(a: *Set, b: *Set) callconv(.c) bool {
    return a == b or (a.numelements >= b.numelements and isPart(b, a));
}

fn B_set_isdisjoint(a: *Set, b: *Set) callconv(.c) bool {
    return isApart(a, b);
}

pub fn B_set_str(s: *const Set, elements: *Show) callconv(.c) *Str {
    const parts = B_listD_new(s.numelements);
    for (s.entries()) |*e| {
        if (!e.isDeleted()) _ = B_list_base_append(parts, elements.repr(e.key));
    }
    return B_strD_join_par('{', parts, '}');
}

// Serialization ///////////////////////////////////////////////////////////////

// The row of a set holds its counts, the mask and the slot where pop() goes on.
// The rows of the Hashable witness and of every slot follow, a hash and an
// element each. Slot 0 is written as a deleted entry, with this hash.
const deleted_hash = std.math.maxInt(u64);

pub fn serializePayload(s: *const Set, id: c_int, state: *State) void {
    const row = @"$add_header"(id, 4, state);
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

pub fn deserializePayload(s: *Set, row: *Row, state: *State) void {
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
        common.raise(&B_ValueErrorG_methods, "invalid serialized set");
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

fn B_setD___serialize__(s: *Set, state: *State) callconv(.c) void {
    if (!dict.serializedBefore(s, class_id, state)) serializePayload(s, class_id, state);
}

fn B_setD___deserialize__(restored: ?*Set, state: *State) callconv(.c) *Set {
    const row = state.takeRow();
    if (dict.restoredBefore(row, state)) |x| return @ptrCast(@alignCast(x));
    const s = restored orelse common.cleared(Set, common.kindOf(Set), &B_setG_methods);
    s.class = &B_setG_methods;
    dict.register(s, state);
    deserializePayload(s, row, state);
    return s;
}

// Iterators ///////////////////////////////////////////////////////////////////

// struct B_IteratorD_set
const SetIterator = extern struct {
    class: *const Methods = &B_IteratorD_setG_methods,
    src: ?*Set,
    // The slot to go on at. Slot 0 has no element
    nxt: u64 = 1,
};

const Methods = common.IteratorClass(SetIterator, Set);

fn next(it: *SetIterator, out: *Word) callconv(.c) bool {
    const s = it.src.?;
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

fn B_set_iter(s: *Set) callconv(.c) *Iterator {
    return @ptrCast(common.new(SetIterator{ .src = s }));
}

fn initIterator(it: *SetIterator, s: *Set) callconv(.c) void {
    it.src = s;
    it.nxt = 1;
}

fn serializeIterator(it: *SetIterator, state: *State) callconv(.c) void {
    common.stepSerialize(it.src, state);
    common.stepSerialize(int.boxed(it.nxt), state);
}

fn deserializeIterator(restored: ?*SetIterator, state: *State) callconv(.c) *SetIterator {
    const it = restored orelse it: {
        const it = common.cleared(SetIterator, common.kindOf(SetIterator), &B_IteratorD_setG_methods);
        dict.register(it, state);
        break :it it;
    };
    const s: *Set = @ptrCast(@alignCast(common.stepDeserialize(state).?));
    if (s.class != &B_setG_methods and s.class != &B_isetG_methods)
        common.raise(&B_ValueErrorG_methods, "set iterator source is not a set");
    wbar.store(&it.src, s);
    it.nxt = @max(1, @as(u64, @bitCast(dict.unboxed(state).val)));
    return it;
}

var B_IteratorD_setG_methods: Methods = .{
    .class = .{ .name = "B_IteratorD_set", .superclass = &B_IteratorG_methods },
    .__init__ = &initIterator,
    .__serialize__ = &serializeIterator,
    .__deserialize__ = &deserializeIterator,
    .__next__ = &next,
};

// Protocols ///////////////////////////////////////////////////////////////////

// struct B_SetD_set
const SetWitness = extern struct {
    class: *Class,
    parents: [6]*anyopaque,
    element: *Hashable,
};

fn B_SetD_setD___iter__(_: *anyopaque, s: *Set) callconv(.c) *Iterator {
    return B_set_iter(s);
}

fn B_SetD_setD___fromiter__(wit: *SetWitness, iterable_wit: ?*Iterable, iterable: Word) callconv(.c) *Set {
    return B_setG_new(wit.element, iterable_wit, iterable);
}

fn B_SetD_setD___len__(_: *anyopaque, s: *Set) callconv(.c) i64 {
    return s.numelements;
}

fn B_SetD_setD___contains__(_: *anyopaque, s: *Set, x: Word) callconv(.c) bool {
    return B_set_contains(s, x);
}

fn B_SetD_setD___containsnot__(_: *anyopaque, s: *Set, x: Word) callconv(.c) bool {
    return !B_set_contains(s, x);
}

fn B_SetD_setD_isdisjoint(_: *anyopaque, a: *Set, b: *Set) callconv(.c) bool {
    return B_set_isdisjoint(a, b);
}

fn B_SetD_setD_add(_: *anyopaque, s: *Set, x: Word) callconv(.c) Word {
    return B_set_add(s, x);
}

fn B_SetD_setD_discard(_: *anyopaque, s: *Set, x: Word) callconv(.c) Word {
    return B_set_discard(s, x);
}

fn B_SetD_setD_pop(_: *anyopaque, s: *Set) callconv(.c) Word {
    return B_set_pop(s);
}

fn B_SetD_setD_update(_: *anyopaque, s: *Set, wit: *Iterable, other: Word) callconv(.c) Word {
    return B_set_update(s, wit, other);
}

fn B_OrdD_SetD_setD___eq__(_: *anyopaque, a: *Set, b: *Set) callconv(.c) bool {
    return B_set_eq(a, b);
}

fn B_OrdD_SetD_setD___ne__(_: *anyopaque, a: *Set, b: *Set) callconv(.c) bool {
    return !B_set_eq(a, b);
}

fn B_OrdD_SetD_setD___lt__(_: *anyopaque, a: *Set, b: *Set) callconv(.c) bool {
    return B_set_gt(b, a);
}

fn B_OrdD_SetD_setD___le__(_: *anyopaque, a: *Set, b: *Set) callconv(.c) bool {
    return B_set_ge(b, a);
}

fn B_OrdD_SetD_setD___gt__(_: *anyopaque, a: *Set, b: *Set) callconv(.c) bool {
    return B_set_gt(a, b);
}

fn B_OrdD_SetD_setD___ge__(_: *anyopaque, a: *Set, b: *Set) callconv(.c) bool {
    return B_set_ge(a, b);
}

fn B_MinusD_SetD_setD___sub__(_: *anyopaque, a: *Set, b: *Set) callconv(.c) *Set {
    return B_set_sub(a, b);
}

fn B_MinusD_SetD_setD___isub__(_: *anyopaque, a: *Set, b: *Set) callconv(.c) *Set {
    return B_set_isub(a, b);
}

fn B_LogicalD_SetD_setD___and__(_: *anyopaque, a: *Set, b: *Set) callconv(.c) *Set {
    return B_set_and(a, b);
}

fn B_LogicalD_SetD_setD___or__(_: *anyopaque, a: *Set, b: *Set) callconv(.c) *Set {
    return B_set_or(a, b);
}

fn B_LogicalD_SetD_setD___xor__(_: *anyopaque, a: *Set, b: *Set) callconv(.c) *Set {
    return B_set_xor(a, b);
}

fn B_LogicalD_SetD_setD___iand__(_: *anyopaque, a: *Set, b: *Set) callconv(.c) *Set {
    return B_set_iand(a, b);
}

fn B_LogicalD_SetD_setD___ior__(_: *anyopaque, a: *Set, b: *Set) callconv(.c) *Set {
    return B_set_ior(a, b);
}

fn B_LogicalD_SetD_setD___ixor__(_: *anyopaque, a: *Set, b: *Set) callconv(.c) *Set {
    return B_set_ixor(a, b);
}

fn B_BoolD_setD___bool__(_: *anyopaque, s: *Set) callconv(.c) bool {
    return s.numelements > 0;
}

// struct B_ShowD_set and B_ShowD_iset
pub const ShowWitness = extern struct {
    class: *Class,
    hash: *Hashable,
    element: *Show,
};

fn B_ShowD_setD___str__(wit: *ShowWitness, s: *Set) callconv(.c) *Str {
    return B_set_str(s, wit.element);
}

fn B_ShowD_setD___repr__(wit: *ShowWitness, s: *Set) callconv(.c) *Str {
    return B_set_str(s, wit.element);
}

// What this file exports
pub const c_exports = .{
    .{ "B_set_tableG_classes", &B_set_tableG_classes },
    .{ "B_set_register_tables", &B_set_register_tables },
    .{ "B_set_add", &B_set_add },
    .{ "B_set_discard", &B_set_discard },
    .{ "B_set_pop", &B_set_pop },
    .{ "B_set_update", &B_set_update },
    .{ "B_set_ior", &B_set_ior },
    .{ "B_set_isub", &B_set_isub },
    .{ "B_set_iand", &B_set_iand },
    .{ "B_set_ixor", &B_set_ixor },
    .{ "B_set_or", &B_set_or },
    .{ "B_set_and", &B_set_and },
    .{ "B_set_sub", &B_set_sub },
    .{ "B_set_xor", &B_set_xor },
    .{ "B_setG_new", &B_setG_new },
    .{ "B_set_sized", &B_set_sized },
    .{ "B_setD___init__", &B_setD___init__ },
    .{ "B_set_bool", &B_set_bool },
    .{ "B_set_contains", &B_set_contains },
    .{ "B_set_eq", &B_set_eq },
    .{ "B_set_gt", &B_set_gt },
    .{ "B_set_ge", &B_set_ge },
    .{ "B_set_isdisjoint", &B_set_isdisjoint },
    .{ "B_set_str", &B_set_str },
    .{ "B_setD___serialize__", &B_setD___serialize__ },
    .{ "B_setD___deserialize__", &B_setD___deserialize__ },
    .{ "B_set_iter", &B_set_iter },
    .{ "B_IteratorD_setG_methods", &B_IteratorD_setG_methods },
    .{ "B_SetD_setD___iter__", &B_SetD_setD___iter__ },
    .{ "B_SetD_setD___fromiter__", &B_SetD_setD___fromiter__ },
    .{ "B_SetD_setD___len__", &B_SetD_setD___len__ },
    .{ "B_SetD_setD___contains__", &B_SetD_setD___contains__ },
    .{ "B_SetD_setD___containsnot__", &B_SetD_setD___containsnot__ },
    .{ "B_SetD_setD_isdisjoint", &B_SetD_setD_isdisjoint },
    .{ "B_SetD_setD_add", &B_SetD_setD_add },
    .{ "B_SetD_setD_discard", &B_SetD_setD_discard },
    .{ "B_SetD_setD_pop", &B_SetD_setD_pop },
    .{ "B_SetD_setD_update", &B_SetD_setD_update },
    .{ "B_OrdD_SetD_setD___eq__", &B_OrdD_SetD_setD___eq__ },
    .{ "B_OrdD_SetD_setD___ne__", &B_OrdD_SetD_setD___ne__ },
    .{ "B_OrdD_SetD_setD___lt__", &B_OrdD_SetD_setD___lt__ },
    .{ "B_OrdD_SetD_setD___le__", &B_OrdD_SetD_setD___le__ },
    .{ "B_OrdD_SetD_setD___gt__", &B_OrdD_SetD_setD___gt__ },
    .{ "B_OrdD_SetD_setD___ge__", &B_OrdD_SetD_setD___ge__ },
    .{ "B_MinusD_SetD_setD___sub__", &B_MinusD_SetD_setD___sub__ },
    .{ "B_MinusD_SetD_setD___isub__", &B_MinusD_SetD_setD___isub__ },
    .{ "B_LogicalD_SetD_setD___and__", &B_LogicalD_SetD_setD___and__ },
    .{ "B_LogicalD_SetD_setD___or__", &B_LogicalD_SetD_setD___or__ },
    .{ "B_LogicalD_SetD_setD___xor__", &B_LogicalD_SetD_setD___xor__ },
    .{ "B_LogicalD_SetD_setD___iand__", &B_LogicalD_SetD_setD___iand__ },
    .{ "B_LogicalD_SetD_setD___ior__", &B_LogicalD_SetD_setD___ior__ },
    .{ "B_LogicalD_SetD_setD___ixor__", &B_LogicalD_SetD_setD___ixor__ },
    .{ "B_BoolD_setD___bool__", &B_BoolD_setD___bool__ },
    .{ "B_ShowD_setD___str__", &B_ShowD_setD___str__ },
    .{ "B_ShowD_setD___repr__", &B_ShowD_setD___repr__ },
};

comptime {
    common.exportAll(@This());
}
