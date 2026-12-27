// The immutable list: what generated code, the C runtime and the protocols
// call. ilist_tree.zig has its forms and the operations on them.

const std = @import("std");
const common = @import("common.zig");
const ilist = @import("ilist_tree.zig");
const dict = @import("dict.zig");
const int = @import("int.zig");
const wbar = @import("../rts/wbar.zig");

const Word = common.Word;
const Class = common.Class;
const Str = common.Str;
const Eq = common.Eq;
const Ord = common.Ord;
const Iterable = common.Iterable;
const Iterator = common.Iterator;
const List = common.List;
const Show = common.Show;
const State = common.State;
const Ilist = ilist.Ilist;

// ILIST_ID in registration.h
const class_id = 71;

extern var B_ilistG_methods: Class;
extern var B_IteratorG_methods: Class;
extern var B_CollectionD_ISequenceD_ilistG_instance: Iterable;
extern var B_CollectionD_SequenceD_listG_instance: Iterable;
extern const list_getitem_msg: Str;

extern fn B_IndexError_raise(index: i64, message: *const Str) noreturn;
extern fn B_listG_new(wit: *Iterable, iterable: Word) *List;
extern fn B_list_base_str(list: *List, show: *Show) *Str;
extern fn @"$FORMAT_len"(format: [*:0]const u8, nbytes: i64, ...) *Str;
extern fn normalize_slice(slc: *anyopaque, len: i64, slen: *i64, start: *i64, stop: *i64, step: *i64) void;
extern fn @"$val_serialize"(id: c_int, val: *const anyopaque, state: *State) void;
extern fn @"$val_deserialize"(state: *State) usize;

fn B_ilist_run(il: *Ilist, i: i64, start: *i64, n: *i64) callconv(.c) [*]const Word {
    const run = ilist.runAt(il, @intCast(i));
    start.* = @intCast(run.start);
    n.* = @intCast(run.data.len);
    return run.data.ptr;
}

fn B_ilist_contiguous(il: *Ilist) callconv(.c) *Ilist {
    return ilist.contiguous(il);
}

fn B_ilist_bool(il: *Ilist) callconv(.c) bool {
    return il.length > 0;
}

fn B_ilist_getitem(il: *Ilist, n: i64) callconv(.c) Word {
    const i = if (n < 0) il.length + n else n;
    if (i < 0 or i >= il.length) B_IndexError_raise(i, &list_getitem_msg);
    return ilist.get(il, @intCast(i));
}

fn B_ilist_getslice(il: *Ilist, slc: *anyopaque) callconv(.c) *Ilist {
    var start: i64 = undefined;
    var stop: i64 = undefined;
    var step: i64 = undefined;
    var len: i64 = undefined;
    normalize_slice(slc, il.length, &len, &start, &stop, &step);
    if (len == 0) return B_ilist_zero();
    if (step == 1) return ilist.slice(il, @intCast(start), @intCast(start + len));
    const data = common.elems(@intCast(len));
    var r: ilist.Reader = .{ .il = il };
    for (data, 0..) |*x, i| x.* = r.read(@intCast(start + @as(i64, @intCast(i)) * step));
    return ilist.fromElems(data);
}

fn B_ilist_add(a: *Ilist, b: *Ilist) callconv(.c) *Ilist {
    return ilist.add(a, b);
}

fn B_ilist_mul(il: *Ilist, count: i64) callconv(.c) *Ilist {
    return ilist.mul(il, count);
}

fn B_ilist_zero() callconv(.c) *Ilist {
    return @constCast(&ilist.empty);
}

fn B_ilist_str(il: *Ilist, elements: *Show) callconv(.c) *Str {
    const flat: *List = @ptrCast(ilist.contiguous(il));
    return @"$FORMAT_len"("ilist(%s)", 9, B_list_base_str(flat, elements));
}

// Comparisons /////////////////////////////////////////////////////////////////

fn equal(a: *Ilist, b: *Ilist, wit: *Eq) bool {
    if (a == b) return true;
    if (a.length != b.length) return false;
    var ra: ilist.Reader = .{ .il = a };
    var rb: ilist.Reader = .{ .il = b };
    for (0..a.len()) |i|
        if (wit.ne(ra.read(i), rb.read(i))) return false;
    return true;
}

fn less(a: *Ilist, b: *Ilist, wit: *Ord) bool {
    var ra: ilist.Reader = .{ .il = a };
    var rb: ilist.Reader = .{ .il = b };
    for (0..@min(a.len(), b.len())) |i|
        if (!wit.eq(ra.read(i), rb.read(i))) return wit.lt(ra.read(i), rb.read(i));
    return a.length < b.length;
}

fn contains(il: *Ilist, wit: *Eq, x: Word) bool {
    var r: ilist.Reader = .{ .il = il };
    for (0..il.len()) |i|
        if (wit.eq(x, r.read(i))) return true;
    return false;
}

// Construction, freeze and serialization //////////////////////////////////////

// A flat ilist with the elements of list in an array of its own
fn B_FreezeD_listD_freeze(_: *anyopaque, list: *List) callconv(.c) *Ilist {
    if (list.length == 0) return B_ilist_zero();
    const data = common.elems(@intCast(list.length));
    @memcpy(data, list.data.?[0..data.len]);
    return ilist.fromElems(data);
}

// A flat ilist of the elements of iterable: iterable itself if it is one
fn B_ilistG_new(iterable_wit: ?*Iterable, iterable: Word) callconv(.c) *Ilist {
    const x = iterable orelse return B_ilist_zero();
    const wit = iterable_wit orelse return B_ilist_zero();
    if (wit == &B_CollectionD_ISequenceD_ilistG_instance) {
        const il: *Ilist = @ptrCast(@alignCast(x));
        return if (il.data != null and il.part == null) il else ilist.copy(il, 0, il.len());
    }
    if (wit == &B_CollectionD_SequenceD_listG_instance)
        return B_FreezeD_listD_freeze(wit, @ptrCast(@alignCast(x)));
    // Nothing else has the array of this list
    const list = B_listG_new(wit, x);
    return if (list.length == 0) B_ilist_zero() else ilist.fromElems(list.data.?[0..@intCast(list.length)]);
}

fn B_ilistD___init__(self: *Ilist, wit: ?*Iterable, iterable: Word) callconv(.c) Word {
    const il = B_ilistG_new(wit, iterable);
    self.data = il.data;
    self.length = il.length;
    self.part = il.part;
    return null;
}

// class_id is above ITEM_ID, so $step_serialize has emitted the header row and
// $step_deserialize has read it. The next row holds the length, and the rows
// of the elements follow.
fn B_ilistD___serialize__(il: *Ilist, state: *State) callconv(.c) void {
    @"$val_serialize"(class_id, &il.length, state);
    var r: ilist.Reader = .{ .il = il };
    for (0..il.len()) |i| common.stepSerialize(r.read(i), state);
}

// $DNEW in common.h: an object to restore, registered under the number of its
// row before its attributes are restored, as they may lead back to it
fn unfilled(comptime T: type, class: *const anyopaque, state: *State) *T {
    const x = common.cleared(T, common.kindOf(T), class);
    dict.register(x, state);
    return x;
}

// Every form is restored flat
fn B_ilistD___deserialize__(restored: ?*Ilist, state: *State) callconv(.c) *Ilist {
    const self = restored orelse unfilled(Ilist, &B_ilistG_methods, state);
    const len: i64 = @bitCast(@"$val_deserialize"(state));
    ilist.checkLen(len);
    self.length = len;
    self.part = null;
    if (len <= 0) {
        self.data = null;
        return self;
    }
    const data = common.elems(@intCast(len));
    // The elements may lead back to self, so it gets the array before them
    wbar.store(&self.data, data.ptr);
    for (data) |*x| x.* = common.stepDeserialize(state);
    return self;
}

// Iterators ///////////////////////////////////////////////////////////////////

// struct B_IteratorD_ilist
const IlistIterator = extern struct {
    class: *const common.IteratorClass(IlistIterator, Ilist) = &B_IteratorD_ilistG_methods,
    src: *Ilist,
    nxt: i64 = 0,
    run_end: i64 = 0,
    base: usize = 0,

    // Whether src has an element at index nxt, and if so, the run that holds
    // it set in run_end and base
    fn startRun(it: *IlistIterator) bool {
        if (it.nxt >= it.src.length) return false;
        const run = ilist.runAt(it.src, @intCast(it.nxt));
        it.run_end = @intCast(run.start + run.data.len);
        it.base = @intFromPtr(run.data.ptr) -% run.start * @sizeOf(Word);
        return true;
    }

    fn next(it: *IlistIterator, out: *Word) callconv(.c) bool {
        const nxt = it.nxt;
        if (nxt >= it.run_end and !it.startRun()) return false;
        it.nxt = nxt + 1;
        const addr = it.base +% @as(usize, @bitCast(nxt)) * @sizeOf(Word);
        out.* = @as(*const Word, @ptrFromInt(addr)).*;
        return true;
    }

    fn init(it: *IlistIterator, src: *Ilist) callconv(.c) void {
        it.src = src;
        it.nxt = 0;
        it.run_end = 0;
        it.base = 0;
    }

    fn serialize(it: *IlistIterator, state: *State) callconv(.c) void {
        common.stepSerialize(it.src, state);
        common.stepSerialize(int.boxed(it.nxt), state);
    }

    fn deserialize(restored: ?*IlistIterator, state: *State) callconv(.c) *IlistIterator {
        const it = restored orelse unfilled(IlistIterator, &B_IteratorD_ilistG_methods, state);
        wbar.store(&it.src, @ptrCast(@alignCast(common.stepDeserialize(state).?)));
        it.nxt = @as(*common.Int, @ptrCast(@alignCast(common.stepDeserialize(state).?))).val;
        it.run_end = 0;
        it.base = 0;
        return it;
    }
};

var B_IteratorD_ilistG_methods: common.IteratorClass(IlistIterator, Ilist) = .{
    .class = .{ .name = "B_IteratorD_ilist", .superclass = &B_IteratorG_methods },
    .__init__ = IlistIterator.init,
    .__serialize__ = IlistIterator.serialize,
    .__deserialize__ = IlistIterator.deserialize,
    .__next__ = IlistIterator.next,
};

fn B_ilist_iter_init(it: *IlistIterator, src: *Ilist) callconv(.c) *Iterator {
    it.* = .{ .src = src };
    return @ptrCast(it);
}

fn B_ilist_iter(il: *Ilist) callconv(.c) *Iterator {
    return @ptrCast(common.new(IlistIterator{ .src = il }));
}

fn B_ilist_reversed(il: *Ilist) callconv(.c) *Iterator {
    if (il.length == 0) return B_ilist_iter(il);
    const data = common.elems(il.len());
    var r: ilist.Reader = .{ .il = il };
    for (data, 1..) |*x, i| x.* = r.read(data.len - i);
    return B_ilist_iter(ilist.fromElems(data));
}

// Protocols ///////////////////////////////////////////////////////////////////

fn B_ISequenceD_ilistD___getitem__(_: *anyopaque, il: *Ilist, n: *common.Int) callconv(.c) Word {
    return B_ilist_getitem(il, n.val);
}

fn B_ISequenceD_ilistD___getslice__(_: *anyopaque, il: *Ilist, slc: *anyopaque) callconv(.c) *Ilist {
    return B_ilist_getslice(il, slc);
}

fn B_ISequenceD_ilistD___reversed__(_: *anyopaque, il: *Ilist) callconv(.c) *Iterator {
    return B_ilist_reversed(il);
}

fn B_CollectionD_ISequenceD_ilistD___iter__(_: *anyopaque, il: *Ilist) callconv(.c) *Iterator {
    return B_ilist_iter(il);
}

fn B_CollectionD_ISequenceD_ilistD___fromiter__(_: *anyopaque, wit: ?*Iterable, iterable: Word) callconv(.c) *Ilist {
    return B_ilistG_new(wit, iterable);
}

fn B_CollectionD_ISequenceD_ilistD___len__(_: *anyopaque, il: *Ilist) callconv(.c) i64 {
    return il.length;
}

fn B_TimesD_ISequenceD_ilistD___add__(_: *anyopaque, a: *Ilist, b: *Ilist) callconv(.c) *Ilist {
    return ilist.add(a, b);
}

fn B_TimesD_ISequenceD_ilistD___zero__(_: *anyopaque) callconv(.c) *Ilist {
    return B_ilist_zero();
}

fn B_TimesD_ISequenceD_ilistD___mul__(_: *anyopaque, il: *Ilist, n: *common.Int) callconv(.c) *Ilist {
    return ilist.mul(il, n.val);
}

// struct B_ContainerD_ilist
const ContainerWitness = extern struct {
    class: *Class,
    parents: [3]*anyopaque,
    elem: *Eq,
};

fn B_ContainerD_ilistD___contains__(wit: *ContainerWitness, il: *Ilist, x: Word) callconv(.c) bool {
    return contains(il, wit.elem, x);
}

fn B_ContainerD_ilistD___containsnot__(wit: *ContainerWitness, il: *Ilist, x: Word) callconv(.c) bool {
    return !contains(il, wit.elem, x);
}

// struct B_EqD_ilist, B_OrdD_ilist and B_ShowD_ilist, of a witness of Elem
fn Witness(comptime Elem: type) type {
    return extern struct {
        class: *Class,
        elem: *Elem,
    };
}

fn B_EqD_ilistD___eq__(wit: *Witness(Eq), a: *Ilist, b: *Ilist) callconv(.c) bool {
    return equal(a, b, wit.elem);
}

fn B_OrdD_ilistD___lt__(wit: *Witness(Ord), a: *Ilist, b: *Ilist) callconv(.c) bool {
    return less(a, b, wit.elem);
}

fn B_BoolD_ilistD___bool__(_: *anyopaque, il: *Ilist) callconv(.c) bool {
    return il.length > 0;
}

fn B_ShowD_ilistD___str__(wit: *Witness(Show), il: *Ilist) callconv(.c) *Str {
    return B_ilist_str(il, wit.elem);
}

fn B_ShowD_ilistD___repr__(wit: *Witness(Show), il: *Ilist) callconv(.c) *Str {
    return B_ilist_str(il, wit.elem);
}

// What this file exports
pub const c_exports = .{
    .{ "B_ilist_run", &B_ilist_run },
    .{ "B_ilist_contiguous", &B_ilist_contiguous },
    .{ "B_ilist_bool", &B_ilist_bool },
    .{ "B_ilist_getitem", &B_ilist_getitem },
    .{ "B_ilist_getslice", &B_ilist_getslice },
    .{ "B_ilist_add", &B_ilist_add },
    .{ "B_ilist_mul", &B_ilist_mul },
    .{ "B_ilist_zero", &B_ilist_zero },
    .{ "B_ilist_str", &B_ilist_str },
    .{ "B_FreezeD_listD_freeze", &B_FreezeD_listD_freeze },
    .{ "B_ilistG_new", &B_ilistG_new },
    .{ "B_ilistD___init__", &B_ilistD___init__ },
    .{ "B_ilistD___serialize__", &B_ilistD___serialize__ },
    .{ "B_ilistD___deserialize__", &B_ilistD___deserialize__ },
    .{ "B_IteratorD_ilistG_methods", &B_IteratorD_ilistG_methods },
    .{ "B_ilist_iter_init", &B_ilist_iter_init },
    .{ "B_ilist_iter", &B_ilist_iter },
    .{ "B_ilist_reversed", &B_ilist_reversed },
    .{ "B_ISequenceD_ilistD___getitem__", &B_ISequenceD_ilistD___getitem__ },
    .{ "B_ISequenceD_ilistD___getslice__", &B_ISequenceD_ilistD___getslice__ },
    .{ "B_ISequenceD_ilistD___reversed__", &B_ISequenceD_ilistD___reversed__ },
    .{ "B_CollectionD_ISequenceD_ilistD___iter__", &B_CollectionD_ISequenceD_ilistD___iter__ },
    .{ "B_CollectionD_ISequenceD_ilistD___fromiter__", &B_CollectionD_ISequenceD_ilistD___fromiter__ },
    .{ "B_CollectionD_ISequenceD_ilistD___len__", &B_CollectionD_ISequenceD_ilistD___len__ },
    .{ "B_TimesD_ISequenceD_ilistD___add__", &B_TimesD_ISequenceD_ilistD___add__ },
    .{ "B_TimesD_ISequenceD_ilistD___zero__", &B_TimesD_ISequenceD_ilistD___zero__ },
    .{ "B_TimesD_ISequenceD_ilistD___mul__", &B_TimesD_ISequenceD_ilistD___mul__ },
    .{ "B_ContainerD_ilistD___contains__", &B_ContainerD_ilistD___contains__ },
    .{ "B_ContainerD_ilistD___containsnot__", &B_ContainerD_ilistD___containsnot__ },
    .{ "B_EqD_ilistD___eq__", &B_EqD_ilistD___eq__ },
    .{ "B_OrdD_ilistD___lt__", &B_OrdD_ilistD___lt__ },
    .{ "B_BoolD_ilistD___bool__", &B_BoolD_ilistD___bool__ },
    .{ "B_ShowD_ilistD___str__", &B_ShowD_ilistD___str__ },
    .{ "B_ShowD_ilistD___repr__", &B_ShowD_ilistD___repr__ },
};

comptime {
    common.exportAll(@This());
}
