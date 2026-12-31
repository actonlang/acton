// The immutable set: what generated code, the C runtime and the protocols
// call. slot_table.zig has the table of a flat one, and hash_tree.zig the
// other form and the operations. A set has no order, so an operation can take
// its operands in the order that makes it cheaper.

const std = @import("std");
const common = @import("common.zig");
const hash_table = @import("hash_table.zig");
const hash_tree = @import("hash_tree.zig");
const slot_table = @import("slot_table.zig");
const dict = @import("dict.zig");
const idict = @import("idict.zig");
const int = @import("int.zig");
const registration = @import("registration.zig");
const set = @import("set.zig");

const Word = common.Word;
const Class = common.Class;
const Str = common.Str;
const Hashable = common.Hashable;
const Hasher = common.Hasher;
const Iterable = common.Iterable;
const Iterator = common.Iterator;
const NoneType = common.Opaque("struct B_NoneType");
const Show = common.Show;
const State = common.State;
const Slots = slot_table.Slots;
const Set = set.Set;

const class_id = registration.id("ISET_ID");

// struct B_iset
pub const Iset = extern struct {
    class: *Class,
    val: Slots,

    pub const c_name = "struct B_iset";
    pub const c_fields = .{ .val = "" };

    // The operations, for both forms
    pub const ops = hash_tree.Values(Iset, "iset", &c.B_isetG_methods);
    pub const Iter = ops.Iter;

    // A flat iset of the elements of iterable: iterable itself if it is one
    fn new(hashwit: *Hashable, wit: ?*Iterable, iterable: Word) callconv(.c) *Iset {
        if (wit != null and iterable != null) {
            if (view(hashwit, iterable.?)) |s| {
                if (s.class == &c.B_isetG_methods and !s.val.isChanged()) return s;
            }
        }
        return ops.newValue(set.collected(hashwit, wit, iterable));
    }

    pub fn __init__(self: *Iset, hashwit: *Hashable, wit: ?*Iterable, iterable: Word) callconv(.c) ?*NoneType {
        self.val = new(hashwit, wit, iterable).val;
        return null;
    }

    // x as an iset, if it is a set or an iset that hashes its elements as
    // hashwit does. A set has the fields of a flat iset.
    pub fn view(hashwit: *Hashable, x: *anyopaque) ?*Iset {
        const s: *Iset = @ptrCast(@alignCast(x));
        if (s.class != &c.B_setG_methods and s.class != &c.B_isetG_methods) return null;
        return if (hash_table.sameHashing(hashwit, s.val.hashwit)) s else null;
    }

    // An iset is restored flat
    pub fn __serialize__(s: *Iset, state: *State) callconv(.c) void {
        set.serializeSlots(&s.flat().val, class_id, state);
    }

    pub fn __deserialize__(restored: ?*Iset, state: *State) callconv(.c) *Iset {
        const s = dict.restoredValue(Iset, &c.B_isetG_methods, restored, state);
        set.deserializeSlots(&s.val, state.takeRow(), state);
        return s;
    }

    // What generated code calls for an iset without a witness

    fn iter(s: *Iset) callconv(.c) *Iterator {
        return @ptrCast(Iter.new(&IteratorD_iset, s));
    }

    fn @"bool"(s: *Iset) callconv(.c) bool {
        return s.val.numelements > 0;
    }

    fn contains(s: *Iset, x: Word) callconv(.c) bool {
        return ops.lookup(s, x) != null;
    }

    fn @"or"(a: *Iset, b: *Iset) callconv(.c) *Iset {
        if (b.val.numelements > a.val.numelements) return b.@"or"(a);
        if (a == b or b.val.numelements == 0) return a;
        if (ops.isFew(a, b.val.len())) return ops.eitherFew(a, b);
        const res = a.copied(b.val.len());
        res.val.addAll(&b.flat().val);
        return res.unlessAll(a);
    }

    fn @"and"(a: *Iset, b: *Iset) callconv(.c) *Iset {
        if (b.val.numelements < a.val.numelements) return b.@"and"(a);
        if (a == b) return a;
        const res = if (areFlat(a, b)) ops.newValue(a.val.both(&b.val)) else a.filtered(b, true);
        return res.unlessAll(a);
    }

    fn sub(a: *Iset, b: *Iset) callconv(.c) *Iset {
        if (b.val.numelements == 0) return a;
        if (ops.isFew(a, b.val.len())) return ops.withoutFew(a, b);
        if (!areFlat(a, b)) return a.filtered(b, false).unlessAll(a);
        const res = a.copied(0);
        res.val.discardAll(&b.val);
        return res.unlessAll(a);
    }

    fn xor(a: *Iset, b: *Iset) callconv(.c) *Iset {
        if (b.val.numelements > a.val.numelements) return b.xor(a);
        if (b.val.numelements == 0) return a;
        if (ops.isFew(a, b.val.len())) return ops.oneOfFew(a, b);
        const res = a.copied(b.val.len());
        res.val.toggleAll(&b.flat().val);
        return res;
    }

    // s, or if it has changes, a flat iset with its elements
    fn flat(s: *Iset) *Iset {
        return if (s.val.isChanged()) ops.newValue(ops.flat(s, 0)) else s;
    }

    // A new flat iset of the elements of s, to change. It has room for more if
    // s has changes.
    fn copied(s: *const Iset, room: usize) *Iset {
        return ops.newValue(ops.copy(s, room));
    }

    // The elements of a whose presence in b is in, by a walk over a
    fn filtered(a: *const Iset, b: *const Iset, in: bool) *Iset {
        const res = ops.newValue(.{ .hashwit = a.val.hashwit });
        var it = ops.iterate(a);
        while (it.next()) |e| {
            if ((ops.findEntry(b, e, true) != null) == in) res.val.add(e.hash, e.key);
        }
        return res;
    }

    // a if res, which has all elements of a or only elements of a, has as many
    fn unlessAll(res: *Iset, a: *Iset) *Iset {
        return if (res.val.numelements == a.val.numelements) a else res;
    }

    fn areFlat(a: *const Iset, b: *const Iset) bool {
        return !a.val.isChanged() and !b.val.isChanged();
    }

    fn eq(a: *Iset, b: *Iset) callconv(.c) bool {
        if (a == b) return true;
        if (areFlat(a, b)) return a.val.table == b.val.table or a.val.equal(&b.val);
        return a.val.numelements == b.val.numelements and ops.isPart(a, b, {});
    }

    fn gt(a: *Iset, b: *Iset) callconv(.c) bool {
        return a.val.numelements > b.val.numelements and b.isPart(a);
    }

    fn ge(a: *Iset, b: *Iset) callconv(.c) bool {
        return a.val.numelements >= b.val.numelements and b.isPart(a);
    }

    // Whether b has every element of a
    fn isPart(a: *const Iset, b: *const Iset) bool {
        return if (areFlat(a, b)) a.val.isPart(&b.val) else ops.isPart(a, b, {});
    }

    fn isdisjoint(a: *Iset, b: *Iset) callconv(.c) bool {
        if (areFlat(a, b)) return a.val.isApart(&b.val);
        return if (b.val.numelements < a.val.numelements) ops.isApart(b, a) else ops.isApart(a, b);
    }

    fn hash(s: *Iset, hasher: *Hasher) callconv(.c) ?*NoneType {
        const n: u64 = @bitCast(s.val.numelements);
        var hashes: Hashes = .{ .xors = Hashes.odd ^ n };
        if (s.val.isChanged()) {
            var it = ops.iterate(s);
            while (it.next()) |e| hashes.add(e.hash);
        } else for (s.val.entries()) |*e| {
            if (!e.isDeleted()) hashes.add(e.hash);
        }
        const parts = [_]u64{ n, hashes.sum, hashes.xors };
        hasher.wyhash.update(std.mem.sliceAsBytes(&parts));
        return null;
    }

    fn text(s: *Iset, elements: *Show) callconv(.c) *Str {
        return c.@"$FORMAT_len"("iset(%s)", 8, set.textOf(&s.flat().val, elements));
    }
};

var IteratorD_iset: common.IteratorClass(Iset.Iter, Iset) =
    idict.iteratorClass(Iset, &IteratorD_iset, "B_IteratorD_iset", &serializeIter, dict.readKey);

fn startIter(it: *Iset.Iter, src: *Iset) callconv(.c) void {
    it.start(src);
}

// The table that an iset with changes is restored with has its elements at other
// positions, so the elements that the iterator has left are saved as an iset of
// their own. A flat iset keeps its positions.
fn serializeIter(it: *Iset.Iter, state: *State) callconv(.c) void {
    var src = it.src;
    var nxt = it.nxt;
    if (src.val.isChanged()) {
        var left: Slots = .{ .hashwit = src.val.hashwit };
        var rest = it.*;
        while (rest.next()) |e| left.add(e.hash, e.key);
        src = Iset.ops.newValue(left);
        nxt = Slots.first;
    }
    common.stepSerialize(src, state);
    common.stepSerialize(int.boxed(nxt), state);
}

const FreezeD_set = opaque {
    pub const c_name = "struct B_FreezeD_set";

    // A flat iset with the elements of s in a table of its own
    pub fn freeze(_: ?*FreezeD_set, s: *Set) callconv(.c) *Iset {
        return Iset.ops.newValue(Iset.ops.copy(@ptrCast(s), 0));
    }
};

// struct B_ISetD_iset
const ISetD_iset = extern struct {
    class: *Class,
    parents: [5]*anyopaque,
    element: *Hashable,

    pub const c_name = "struct B_ISetD_iset";
    pub const c_fields = .{
        .parents = [_][]const u8{ "W_EqD_AD_Container", "W_EqD_AD_ISet", "W_Ord", "W_Logical", "W_Minus" },
        .element = "W_HashableD_AD_ISetD_iset",
    };

    pub fn __iter__(_: ?*ISetD_iset, s: *Iset) callconv(.c) *Iterator {
        return s.iter();
    }

    pub fn __fromiter__(wit: *ISetD_iset, iterable_wit: ?*Iterable, iterable: Word) callconv(.c) *Iset {
        return Iset.new(wit.element, iterable_wit, iterable);
    }

    pub fn __len__(_: ?*ISetD_iset, s: *Iset) callconv(.c) i64 {
        return s.val.numelements;
    }

    pub fn __contains__(_: ?*ISetD_iset, s: *Iset, x: Word) callconv(.c) bool {
        return s.contains(x);
    }

    pub fn __containsnot__(_: ?*ISetD_iset, s: *Iset, x: Word) callconv(.c) bool {
        return !s.contains(x);
    }

    pub fn isdisjoint(_: ?*ISetD_iset, a: *Iset, b: *Iset) callconv(.c) bool {
        return a.isdisjoint(b);
    }
};

const OrdD_ISetD_iset = opaque {
    pub const c_name = "struct B_OrdD_ISetD_iset";

    pub fn __eq__(_: ?*OrdD_ISetD_iset, a: *Iset, b: *Iset) callconv(.c) bool {
        return a.eq(b);
    }

    pub fn __ne__(_: ?*OrdD_ISetD_iset, a: *Iset, b: *Iset) callconv(.c) bool {
        return !a.eq(b);
    }

    pub fn __lt__(_: ?*OrdD_ISetD_iset, a: *Iset, b: *Iset) callconv(.c) bool {
        return b.gt(a);
    }

    pub fn __le__(_: ?*OrdD_ISetD_iset, a: *Iset, b: *Iset) callconv(.c) bool {
        return b.ge(a);
    }

    pub fn __gt__(_: ?*OrdD_ISetD_iset, a: *Iset, b: *Iset) callconv(.c) bool {
        return a.gt(b);
    }

    pub fn __ge__(_: ?*OrdD_ISetD_iset, a: *Iset, b: *Iset) callconv(.c) bool {
        return a.ge(b);
    }
};

const MinusD_ISetD_iset = opaque {
    pub const c_name = "struct B_MinusD_ISetD_iset";

    pub fn __sub__(_: ?*MinusD_ISetD_iset, a: *Iset, b: *Iset) callconv(.c) *Iset {
        return a.sub(b);
    }
};

const LogicalD_ISetD_iset = opaque {
    pub const c_name = "struct B_LogicalD_ISetD_iset";

    pub fn __and__(_: ?*LogicalD_ISetD_iset, a: *Iset, b: *Iset) callconv(.c) *Iset {
        return a.@"and"(b);
    }

    pub fn __or__(_: ?*LogicalD_ISetD_iset, a: *Iset, b: *Iset) callconv(.c) *Iset {
        return a.@"or"(b);
    }

    pub fn __xor__(_: ?*LogicalD_ISetD_iset, a: *Iset, b: *Iset) callconv(.c) *Iset {
        return a.xor(b);
    }
};

const HashableD_iset = opaque {
    pub const c_name = "struct B_HashableD_iset";

    pub fn hash(_: ?*HashableD_iset, s: *Iset, hasher: *Hasher) callconv(.c) ?*NoneType {
        return s.hash(hasher);
    }
};

const BoolD_iset = opaque {
    pub const c_name = "struct B_BoolD_iset";

    pub fn __bool__(_: ?*BoolD_iset, s: *Iset) callconv(.c) bool {
        return s.bool();
    }
};

// struct B_ShowD_iset
const ShowD_iset = extern struct {
    class: *Class,
    hash: *Hashable,
    element: *Show,

    pub const c_name = "struct B_ShowD_iset";
    pub const c_fields = .{ .hash = "W_HashableD_AD_ShowD_iset", .element = "W_ShowD_AD_ShowD_iset" };

    pub fn __str__(wit: *ShowD_iset, s: *Iset) callconv(.c) *Str {
        return s.text(wit.element);
    }

    pub fn __repr__(wit: *ShowD_iset, s: *Iset) callconv(.c) *Str {
        return s.text(wit.element);
    }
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

// What this file uses of C
pub const c = struct {
    pub extern var B_setG_methods: Class;
    pub extern var B_isetG_methods: Class;

    pub extern fn @"$FORMAT_len"(format: [*:0]const u8, nbytes: i64, ...) *Str;
};

// What this file exports
pub const c_exports = .{
    .{ "B_isetG_new", &Iset.new },
    .{ "B_isetD_", Iset },
    .{ "B_iset_iter", &Iset.iter },
    .{ "B_iset_bool", &Iset.bool },
    .{ "B_iset_contains", &Iset.contains },
    .{ "B_iset_or", &Iset.@"or" },
    .{ "B_iset_and", &Iset.@"and" },
    .{ "B_iset_sub", &Iset.sub },
    .{ "B_iset_xor", &Iset.xor },
    .{ "B_iset_eq", &Iset.eq },
    .{ "B_iset_gt", &Iset.gt },
    .{ "B_iset_ge", &Iset.ge },
    .{ "B_iset_isdisjoint", &Iset.isdisjoint },
    .{ "B_iset_hash", &Iset.hash },
    .{ "B_iset_str", &Iset.text },
    .{ "B_IteratorD_isetG_methods", &IteratorD_iset },
    .{ "B_iset_iter_start", &startIter },
    .{ "B_FreezeD_setD_", FreezeD_set },
    .{ "B_ISetD_isetD_", ISetD_iset },
    .{ "B_OrdD_ISetD_isetD_", OrdD_ISetD_iset },
    .{ "B_MinusD_ISetD_isetD_", MinusD_ISetD_iset },
    .{ "B_LogicalD_ISetD_isetD_", LogicalD_ISetD_iset },
    .{ "B_HashableD_isetD_", HashableD_iset },
    .{ "B_BoolD_isetD_", BoolD_iset },
    .{ "B_ShowD_isetD_", ShowD_iset },
};

comptime {
    common.exportAll(@This());
}
