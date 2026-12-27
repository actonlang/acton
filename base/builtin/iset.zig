// The immutable set: what generated code, the C runtime and the protocols
// call. slot_table.zig has the table of a flat one, and hash_tree.zig the
// other form and the operations. A set has no order, so an operation can take
// its operands in the order that makes it cheaper.

const std = @import("std");
const common = @import("common.zig");
const slot_table = @import("slot_table.zig");
const dict = @import("dict.zig");
const idict = @import("idict.zig");
const int = @import("int.zig");
const set = @import("set.zig");

const Word = common.Word;
const Class = common.Class;
const Str = common.Str;
const Hashable = common.Hashable;
const Iterable = common.Iterable;
const Iterator = common.Iterator;
const Show = common.Show;
const State = common.State;

// ISET_ID in registration.h
const class_id = 70;

const Iset = slot_table.Set;
pub const impl = @import("hash_tree.zig").Values(Iset, "iset", &B_isetG_methods);
const Iter = impl.Iter;

extern var B_isetG_methods: Class;

extern fn @"$FORMAT_len"(format: [*:0]const u8, nbytes: i64, ...) *Str;
extern fn zig_hash_wyhash_update(hasher: *anyopaque, bytes: [*]const u8, n: usize) void;

fn B_iset_bool(s: *Iset) callconv(.c) bool {
    return s.numelements > 0;
}

fn B_iset_contains(s: *Iset, x: Word) callconv(.c) bool {
    return impl.lookup(s, x) != null;
}

fn areFlat(a: *const Iset, b: *const Iset) bool {
    return !a.isChanged() and !b.isChanged();
}

// s, or if it has changes, a flat iset with its elements
fn flat(s: *Iset) *Iset {
    return if (s.isChanged()) impl.newValue(impl.flat(s, 0)) else s;
}

// A new flat iset of the elements of s, to change. It has room for more if s has
// changes.
fn copied(s: *const Iset, room: usize) *Iset {
    return impl.newValue(impl.copy(s, room));
}

// The elements of a whose presence in b is in, by a walk over a
fn filtered(a: *const Iset, b: *const Iset, in: bool) *Iset {
    const res = impl.newValue(.{ .hashwit = a.hashwit });
    var it = impl.iterate(a);
    while (it.next()) |e| {
        if ((impl.findEntry(b, e, true) != null) == in) res.add(e.hash, e.key);
    }
    return res;
}

// a if res, which has all elements of a or only elements of a, has as many
fn result(res: *Iset, a: *Iset) *Iset {
    return if (res.numelements == a.numelements) a else res;
}

fn B_iset_or(a: *Iset, b: *Iset) callconv(.c) *Iset {
    if (b.numelements > a.numelements) return B_iset_or(b, a);
    if (a == b or b.numelements == 0) return a;
    if (impl.isFew(a, b.len())) return impl.eitherFew(a, b);
    return result(set.B_set_ior(copied(a, b.len()), flat(b)), a);
}

fn B_iset_and(a: *Iset, b: *Iset) callconv(.c) *Iset {
    if (b.numelements < a.numelements) return B_iset_and(b, a);
    if (a == b) return a;
    return result(if (areFlat(a, b)) impl.newValue(set.both(a, b)) else filtered(a, b, true), a);
}

fn B_iset_sub(a: *Iset, b: *Iset) callconv(.c) *Iset {
    if (b.numelements == 0) return a;
    if (impl.isFew(a, b.len())) return impl.withoutFew(a, b);
    return result(if (areFlat(a, b)) set.B_set_isub(copied(a, 0), b) else filtered(a, b, false), a);
}

fn B_iset_xor(a: *Iset, b: *Iset) callconv(.c) *Iset {
    if (b.numelements > a.numelements) return B_iset_xor(b, a);
    if (b.numelements == 0) return a;
    if (impl.isFew(a, b.len())) return impl.oneOfFew(a, b);
    return set.B_set_ixor(copied(a, b.len()), flat(b));
}

// Whether b has every element of a
fn isPart(a: *const Iset, b: *const Iset) bool {
    return if (areFlat(a, b)) set.isPart(a, b) else impl.isPart(a, b, {});
}

fn B_iset_eq(a: *Iset, b: *Iset) callconv(.c) bool {
    if (a == b) return true;
    if (areFlat(a, b)) return a.table == b.table or set.equal(a, b);
    return a.numelements == b.numelements and impl.isPart(a, b, {});
}

fn B_iset_gt(a: *Iset, b: *Iset) callconv(.c) bool {
    return a.numelements > b.numelements and isPart(b, a);
}

fn B_iset_ge(a: *Iset, b: *Iset) callconv(.c) bool {
    return a.numelements >= b.numelements and isPart(b, a);
}

fn B_iset_isdisjoint(a: *Iset, b: *Iset) callconv(.c) bool {
    if (areFlat(a, b)) return set.isApart(a, b);
    return if (b.numelements < a.numelements) impl.isApart(b, a) else impl.isApart(a, b);
}

// struct B_hasher in hasher.h
const Hasher = extern struct {
    class: *Class,
    state: *anyopaque,
};

// The hashes of elements, combined in a way that does not depend on their order
const Hashes = struct {
    sum: u64 = 0x1927868237a12d3b,
    xors: u64,

    const odd = 0x9e3779b97f4a7c15;

    inline fn add(h: *Hashes, hash: u64) void {
        h.sum +%= hash;
        h.xors ^= hash +% odd;
    }
};

fn B_iset_hash(s: *Iset, hasher: *Hasher) callconv(.c) Word {
    const n: u64 = @bitCast(s.numelements);
    var hashes: Hashes = .{ .xors = Hashes.odd ^ n };
    if (s.isChanged()) {
        var it = impl.iterate(s);
        while (it.next()) |e| hashes.add(e.hash);
    } else for (s.entries()) |*e| {
        if (!e.isDeleted()) hashes.add(e.hash);
    }
    const parts = [_]u64{ n, hashes.sum, hashes.xors };
    zig_hash_wyhash_update(hasher.state, std.mem.sliceAsBytes(&parts).ptr, @sizeOf(@TypeOf(parts)));
    return null;
}

// Construction, freeze and formatting /////////////////////////////////////////

// A flat iset of the elements of iterable: iterable itself if it is one
fn B_isetG_new(hashwit: *Hashable, wit: ?*Iterable, iterable: Word) callconv(.c) *Iset {
    if (wit != null and iterable != null) {
        if (set.asSet(hashwit, iterable.?)) |s| {
            if (s.class == &B_isetG_methods and !s.isChanged()) return s;
        }
    }
    return impl.newValue(set.collected(hashwit, wit, iterable));
}

fn B_isetD___init__(self: *Iset, hashwit: *Hashable, wit: ?*Iterable, iterable: Word) callconv(.c) Word {
    const s = B_isetG_new(hashwit, wit, iterable);
    const class = self.class;
    self.* = s.*;
    self.class = class;
    return null;
}

// A flat iset with the elements of s in a table of its own
fn B_FreezeD_setD_freeze(_: *anyopaque, s: *Iset) callconv(.c) *Iset {
    return impl.newValue(impl.copy(s, 0));
}

fn B_iset_str(s: *Iset, elements: *Show) callconv(.c) *Str {
    return @"$FORMAT_len"("iset(%s)", 8, set.B_set_str(flat(s), elements));
}

// Serialization ///////////////////////////////////////////////////////////////

// An iset is restored flat
fn B_isetD___serialize__(s: *Iset, state: *State) callconv(.c) void {
    set.serializePayload(flat(s), class_id, state);
}

fn B_isetD___deserialize__(restored: ?*Iset, state: *State) callconv(.c) *Iset {
    const s = dict.restoredValue(Iset, &B_isetG_methods, restored, state);
    set.deserializePayload(s, state.takeRow(), state);
    return s;
}

// Iterators ///////////////////////////////////////////////////////////////////

fn B_iset_iter_start(it: *Iter, src: *Iset) callconv(.c) void {
    it.start(src);
}

// The table that an iset with changes is restored with has its elements at other
// positions, so the elements that the iterator has left are saved as an iset of
// their own. A flat iset keeps its positions.
fn serializeIter(it: *Iter, state: *State) callconv(.c) void {
    var src = it.src;
    var nxt = it.nxt;
    if (src.isChanged()) {
        var left: Iset = .{ .hashwit = src.hashwit };
        var rest = it.*;
        while (rest.next()) |e| left.add(e.hash, e.key);
        src = impl.newValue(left);
        nxt = Iset.first;
    }
    common.stepSerialize(src, state);
    common.stepSerialize(int.boxed(nxt), state);
}

var B_IteratorD_isetG_methods: common.IteratorClass(Iter, Iset) =
    idict.iteratorClass(impl, &B_IteratorD_isetG_methods, "B_IteratorD_iset", &serializeIter, dict.readKey);

fn B_iset_iter(s: *Iset) callconv(.c) *Iterator {
    return @ptrCast(Iter.new(&B_IteratorD_isetG_methods, s));
}

// Protocols ///////////////////////////////////////////////////////////////////

// struct B_ISetD_iset
const SetWitness = extern struct {
    class: *Class,
    parents: [5]*anyopaque,
    element: *Hashable,
};

fn B_ISetD_isetD___iter__(_: *anyopaque, s: *Iset) callconv(.c) *Iterator {
    return B_iset_iter(s);
}

fn B_ISetD_isetD___fromiter__(wit: *SetWitness, iterable_wit: ?*Iterable, iterable: Word) callconv(.c) *Iset {
    return B_isetG_new(wit.element, iterable_wit, iterable);
}

fn B_ISetD_isetD___len__(_: *anyopaque, s: *Iset) callconv(.c) i64 {
    return s.numelements;
}

fn B_ISetD_isetD___contains__(_: *anyopaque, s: *Iset, x: Word) callconv(.c) bool {
    return B_iset_contains(s, x);
}

fn B_ISetD_isetD___containsnot__(_: *anyopaque, s: *Iset, x: Word) callconv(.c) bool {
    return !B_iset_contains(s, x);
}

fn B_ISetD_isetD_isdisjoint(_: *anyopaque, a: *Iset, b: *Iset) callconv(.c) bool {
    return B_iset_isdisjoint(a, b);
}

fn B_OrdD_ISetD_isetD___eq__(_: *anyopaque, a: *Iset, b: *Iset) callconv(.c) bool {
    return B_iset_eq(a, b);
}

fn B_OrdD_ISetD_isetD___ne__(_: *anyopaque, a: *Iset, b: *Iset) callconv(.c) bool {
    return !B_iset_eq(a, b);
}

fn B_OrdD_ISetD_isetD___lt__(_: *anyopaque, a: *Iset, b: *Iset) callconv(.c) bool {
    return B_iset_gt(b, a);
}

fn B_OrdD_ISetD_isetD___le__(_: *anyopaque, a: *Iset, b: *Iset) callconv(.c) bool {
    return B_iset_ge(b, a);
}

fn B_OrdD_ISetD_isetD___gt__(_: *anyopaque, a: *Iset, b: *Iset) callconv(.c) bool {
    return B_iset_gt(a, b);
}

fn B_OrdD_ISetD_isetD___ge__(_: *anyopaque, a: *Iset, b: *Iset) callconv(.c) bool {
    return B_iset_ge(a, b);
}

fn B_MinusD_ISetD_isetD___sub__(_: *anyopaque, a: *Iset, b: *Iset) callconv(.c) *Iset {
    return B_iset_sub(a, b);
}

fn B_LogicalD_ISetD_isetD___and__(_: *anyopaque, a: *Iset, b: *Iset) callconv(.c) *Iset {
    return B_iset_and(a, b);
}

fn B_LogicalD_ISetD_isetD___or__(_: *anyopaque, a: *Iset, b: *Iset) callconv(.c) *Iset {
    return B_iset_or(a, b);
}

fn B_LogicalD_ISetD_isetD___xor__(_: *anyopaque, a: *Iset, b: *Iset) callconv(.c) *Iset {
    return B_iset_xor(a, b);
}

fn B_HashableD_isetD_hash(_: *anyopaque, s: *Iset, hasher: *Hasher) callconv(.c) Word {
    return B_iset_hash(s, hasher);
}

fn B_BoolD_isetD___bool__(_: *anyopaque, s: *Iset) callconv(.c) bool {
    return s.numelements > 0;
}

fn B_ShowD_isetD___str__(wit: *set.ShowWitness, s: *Iset) callconv(.c) *Str {
    return B_iset_str(s, wit.element);
}

fn B_ShowD_isetD___repr__(wit: *set.ShowWitness, s: *Iset) callconv(.c) *Str {
    return B_iset_str(s, wit.element);
}

// What this file exports
pub const c_exports = .{
    .{ "B_iset_bool", &B_iset_bool },
    .{ "B_iset_contains", &B_iset_contains },
    .{ "B_iset_or", &B_iset_or },
    .{ "B_iset_and", &B_iset_and },
    .{ "B_iset_sub", &B_iset_sub },
    .{ "B_iset_xor", &B_iset_xor },
    .{ "B_iset_eq", &B_iset_eq },
    .{ "B_iset_gt", &B_iset_gt },
    .{ "B_iset_ge", &B_iset_ge },
    .{ "B_iset_isdisjoint", &B_iset_isdisjoint },
    .{ "B_iset_hash", &B_iset_hash },
    .{ "B_isetG_new", &B_isetG_new },
    .{ "B_isetD___init__", &B_isetD___init__ },
    .{ "B_FreezeD_setD_freeze", &B_FreezeD_setD_freeze },
    .{ "B_iset_str", &B_iset_str },
    .{ "B_isetD___serialize__", &B_isetD___serialize__ },
    .{ "B_isetD___deserialize__", &B_isetD___deserialize__ },
    .{ "B_iset_iter_start", &B_iset_iter_start },
    .{ "B_IteratorD_isetG_methods", &B_IteratorD_isetG_methods },
    .{ "B_iset_iter", &B_iset_iter },
    .{ "B_ISetD_isetD___iter__", &B_ISetD_isetD___iter__ },
    .{ "B_ISetD_isetD___fromiter__", &B_ISetD_isetD___fromiter__ },
    .{ "B_ISetD_isetD___len__", &B_ISetD_isetD___len__ },
    .{ "B_ISetD_isetD___contains__", &B_ISetD_isetD___contains__ },
    .{ "B_ISetD_isetD___containsnot__", &B_ISetD_isetD___containsnot__ },
    .{ "B_ISetD_isetD_isdisjoint", &B_ISetD_isetD_isdisjoint },
    .{ "B_OrdD_ISetD_isetD___eq__", &B_OrdD_ISetD_isetD___eq__ },
    .{ "B_OrdD_ISetD_isetD___ne__", &B_OrdD_ISetD_isetD___ne__ },
    .{ "B_OrdD_ISetD_isetD___lt__", &B_OrdD_ISetD_isetD___lt__ },
    .{ "B_OrdD_ISetD_isetD___le__", &B_OrdD_ISetD_isetD___le__ },
    .{ "B_OrdD_ISetD_isetD___gt__", &B_OrdD_ISetD_isetD___gt__ },
    .{ "B_OrdD_ISetD_isetD___ge__", &B_OrdD_ISetD_isetD___ge__ },
    .{ "B_MinusD_ISetD_isetD___sub__", &B_MinusD_ISetD_isetD___sub__ },
    .{ "B_LogicalD_ISetD_isetD___and__", &B_LogicalD_ISetD_isetD___and__ },
    .{ "B_LogicalD_ISetD_isetD___or__", &B_LogicalD_ISetD_isetD___or__ },
    .{ "B_LogicalD_ISetD_isetD___xor__", &B_LogicalD_ISetD_isetD___xor__ },
    .{ "B_HashableD_isetD_hash", &B_HashableD_isetD_hash },
    .{ "B_BoolD_isetD___bool__", &B_BoolD_isetD___bool__ },
    .{ "B_ShowD_isetD___str__", &B_ShowD_isetD___str__ },
    .{ "B_ShowD_isetD___repr__", &B_ShowD_isetD___repr__ },
};

comptime {
    common.exportAll(@This());
}
