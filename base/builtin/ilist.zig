// The immutable list: what generated code, the C runtime and the protocols
// call. ilist_tree.zig has its forms and the operations on them.

const std = @import("std");
const common = @import("common.zig");
const ilist_tree = @import("ilist_tree.zig");
const dict = @import("dict.zig");
const int = @import("int.zig");
const registration = @import("registration.zig");
const wbar = @import("../rts/wbar.zig");

const Word = common.Word;
const Class = common.Class;
const Str = common.Str;
const Eq = common.Eq;
const Ord = common.Ord;
const Iterable = common.Iterable;
const Iterator = common.Iterator;
const List = common.List;
const ListBase = common.Opaque("struct B_list_base");
const NoneType = common.Opaque("struct B_NoneType");
const Show = common.Show;
const Slice = @import("slice.zig").Slice;
const State = common.State;

const class_id = registration.id("ILIST_ID");

// struct B_ilist, whose forms ilist.h describes
pub const Ilist = extern struct {
    class: *Class = &c.B_ilistG_methods,
    data: ?[*]const Word = null,
    part: ?*const anyopaque = null,
    length: i64 = 0,

    pub const c_name = "struct B_ilist";

    // A flat ilist of the elements of iterable: iterable itself if it is one
    fn new(iterable_wit: ?*Iterable, iterable: Word) callconv(.c) *Ilist {
        const x = iterable orelse return zero();
        const wit = iterable_wit orelse return zero();
        if (wit == &c.B_CollectionD_ISequenceD_ilistG_instance) {
            const il: *Ilist = @ptrCast(@alignCast(x));
            return if (il.data != null and il.part == null) il else ilist_tree.copy(il, 0, il.len());
        }
        if (wit == &c.B_CollectionD_SequenceD_listG_instance)
            return ofList(@ptrCast(@alignCast(x)));
        // Nothing else has the array of this list
        const list = c.B_listG_new(wit, x);
        return if (list.length == 0) zero() else ilist_tree.fromElems(list.data.?[0..@intCast(list.length)]);
    }

    // A flat ilist with the elements of list in an array of its own
    fn ofList(list: *List) *Ilist {
        if (list.length == 0) return zero();
        const data = common.elems(@intCast(list.length));
        @memcpy(data, list.data.?[0..data.len]);
        return ilist_tree.fromElems(data);
    }

    pub fn __init__(self: *Ilist, wit: ?*Iterable, iterable: Word) callconv(.c) ?*NoneType {
        const il = new(wit, iterable);
        self.data = il.data;
        self.length = il.length;
        self.part = il.part;
        return null;
    }

    // class_id is above ITEM_ID, so $step_serialize has emitted the header row
    // and $step_deserialize has read it. The next row holds the length, and the
    // rows of the elements follow.
    pub fn __serialize__(il: *Ilist, state: *State) callconv(.c) void {
        c.@"$val_serialize"(class_id, &il.length, state);
        var r: ilist_tree.Reader = .{ .il = il };
        for (0..il.len()) |i| common.stepSerialize(r.read(i), state);
    }

    // Every form is restored flat
    pub fn __deserialize__(restored: ?*Ilist, state: *State) callconv(.c) *Ilist {
        const self = restored orelse unfilled(Ilist, &c.B_ilistG_methods, state);
        const n: i64 = @bitCast(@intFromPtr(c.@"$val_deserialize"(state)));
        ilist_tree.checkLen(n);
        self.length = n;
        self.part = null;
        if (n <= 0) {
            self.data = null;
            return self;
        }
        const data = common.elems(@intCast(n));
        // The elements may lead back to self, so it gets the array before them
        wbar.store(&self.data, data.ptr);
        for (data) |*x| x.* = common.stepDeserialize(state);
        return self;
    }

    pub inline fn len(il: *const Ilist) usize {
        return @intCast(il.length);
    }

    pub fn isTree(il: *const Ilist) bool {
        return il.data == null and il.length > 0;
    }

    // The elements, of a value that is no tree
    pub inline fn flat(il: *const Ilist) []const Word {
        return if (il.data) |data| data[0..il.len()] else &.{};
    }

    // What generated code calls for an ilist without a witness

    fn iter(il: *Ilist) callconv(.c) *Iterator {
        return @ptrCast(IteratorD_ilist.new(il));
    }

    fn reversed(il: *Ilist) callconv(.c) *Iterator {
        if (il.length == 0) return il.iter();
        const data = common.elems(il.len());
        var r: ilist_tree.Reader = .{ .il = il };
        for (data, 1..) |*x, i| x.* = r.read(data.len - i);
        return ilist_tree.fromElems(data).iter();
    }

    fn run(il: *Ilist, i: i64, start: *i64, n: *i64) callconv(.c) [*]Word {
        const r = ilist_tree.runAt(il, @intCast(i));
        start.* = @intCast(r.start);
        n.* = @intCast(r.data.len);
        return @constCast(r.data.ptr);
    }

    fn contiguous(il: *Ilist) callconv(.c) *Ilist {
        return ilist_tree.contiguous(il);
    }

    fn @"bool"(il: *Ilist) callconv(.c) bool {
        return il.length > 0;
    }

    fn getitem(il: *Ilist, n: i64) callconv(.c) Word {
        const i = if (n < 0) il.length + n else n;
        if (i < 0 or i >= il.length) c.B_IndexError_raise(i, @constCast(&c.list_getitem_msg));
        return ilist_tree.get(il, @intCast(i));
    }

    fn getslice(il: *Ilist, slc: *Slice) callconv(.c) *Ilist {
        var start: i64 = undefined;
        var stop: i64 = undefined;
        var step: i64 = undefined;
        var n: i64 = undefined;
        c.normalize_slice(slc, il.length, &n, &start, &stop, &step);
        if (n == 0) return zero();
        if (step == 1) return ilist_tree.slice(il, @intCast(start), @intCast(start + n));
        const data = common.elems(@intCast(n));
        var r: ilist_tree.Reader = .{ .il = il };
        for (data, 0..) |*x, i| x.* = r.read(@intCast(start + @as(i64, @intCast(i)) * step));
        return ilist_tree.fromElems(data);
    }

    fn add(a: *Ilist, b: *Ilist) callconv(.c) *Ilist {
        return ilist_tree.add(a, b);
    }

    fn mul(il: *Ilist, count: i64) callconv(.c) *Ilist {
        return ilist_tree.mul(il, count);
    }

    fn zero() callconv(.c) *Ilist {
        return @constCast(&ilist_tree.empty);
    }

    fn text(il: *Ilist, elements: *Show) callconv(.c) *Str {
        const list: *ListBase = @ptrCast(il.contiguous());
        return c.@"$FORMAT_len"("ilist(%s)", 9, c.B_list_base_str(list, elements));
    }

    fn eq(a: *Ilist, b: *Ilist, wit: *Eq) bool {
        if (a == b) return true;
        if (a.length != b.length) return false;
        var ra: ilist_tree.Reader = .{ .il = a };
        var rb: ilist_tree.Reader = .{ .il = b };
        for (0..a.len()) |i|
            if (wit.ne(ra.read(i), rb.read(i))) return false;
        return true;
    }

    fn lt(a: *Ilist, b: *Ilist, wit: *Ord) bool {
        var ra: ilist_tree.Reader = .{ .il = a };
        var rb: ilist_tree.Reader = .{ .il = b };
        for (0..@min(a.len(), b.len())) |i|
            if (!wit.eq(ra.read(i), rb.read(i))) return wit.lt(ra.read(i), rb.read(i));
        return a.length < b.length;
    }

    fn contains(il: *Ilist, wit: *Eq, x: Word) bool {
        var r: ilist_tree.Reader = .{ .il = il };
        for (0..il.len()) |i|
            if (wit.eq(x, r.read(i))) return true;
        return false;
    }
};

// struct B_IteratorD_ilist
pub const IteratorD_ilist = extern struct {
    class: *const Methods = &methods,
    src: *Ilist,
    nxt: i64 = 0,
    run_end: i64 = 0,
    base: usize = 0,

    pub const c_name = "struct B_IteratorD_ilist";

    const Methods = common.IteratorClass(IteratorD_ilist, Ilist);

    fn new(src: *Ilist) *IteratorD_ilist {
        return common.new(IteratorD_ilist{ .src = src });
    }

    fn start(it: *IteratorD_ilist, src: *Ilist) callconv(.c) *Iterator {
        it.* = .{ .src = src };
        return @ptrCast(it);
    }

    fn __init__(it: *IteratorD_ilist, src: *Ilist) callconv(.c) void {
        it.src = src;
        it.nxt = 0;
        it.run_end = 0;
        it.base = 0;
    }

    fn __next__(it: *IteratorD_ilist, out: *Word) callconv(.c) bool {
        const nxt = it.nxt;
        if (nxt >= it.run_end and !it.startRun()) return false;
        it.nxt = nxt + 1;
        const addr = it.base +% @as(usize, @bitCast(nxt)) * @sizeOf(Word);
        out.* = @as(*const Word, @ptrFromInt(addr)).*;
        return true;
    }

    // Whether src has an element at index nxt, and if so, the run that holds
    // it set in run_end and base
    fn startRun(it: *IteratorD_ilist) bool {
        if (it.nxt >= it.src.length) return false;
        const run = ilist_tree.runAt(it.src, @intCast(it.nxt));
        it.run_end = @intCast(run.start + run.data.len);
        it.base = @intFromPtr(run.data.ptr) -% run.start * @sizeOf(Word);
        return true;
    }

    fn __serialize__(it: *IteratorD_ilist, state: *State) callconv(.c) void {
        common.stepSerialize(it.src, state);
        common.stepSerialize(int.boxed(it.nxt), state);
    }

    fn __deserialize__(restored: ?*IteratorD_ilist, state: *State) callconv(.c) *IteratorD_ilist {
        const it = restored orelse unfilled(IteratorD_ilist, &methods, state);
        wbar.store(&it.src, @ptrCast(@alignCast(common.stepDeserialize(state).?)));
        it.nxt = @as(*common.Int, @ptrCast(@alignCast(common.stepDeserialize(state).?))).val;
        it.run_end = 0;
        it.base = 0;
        return it;
    }

    var methods: Methods = .{
        .class = .{ .name = "B_IteratorD_ilist", .descriptor = common.descriptor(IteratorD_ilist), .superclass = &c.B_IteratorG_methods },
        .__init__ = __init__,
        .__serialize__ = __serialize__,
        .__deserialize__ = __deserialize__,
        .__next__ = __next__,
    };
};

// $DNEW in common.h: an object to restore, registered under the number of its
// row before its attributes are restored, as they may lead back to it
fn unfilled(comptime T: type, class: *const anyopaque, state: *State) *T {
    const x = common.cleared(T, common.kindOf(T), class);
    dict.register(x, state);
    return x;
}

const FreezeD_list = opaque {
    pub const c_name = "struct B_FreezeD_list";

    pub fn freeze(_: ?*FreezeD_list, list: *List) callconv(.c) *Ilist {
        return Ilist.ofList(list);
    }
};

const ISequenceD_ilist = opaque {
    pub const c_name = "struct B_ISequenceD_ilist";

    pub fn __getitem__(_: ?*ISequenceD_ilist, il: *Ilist, n: *common.Int) callconv(.c) Word {
        return il.getitem(n.val);
    }

    pub fn __getslice__(_: ?*ISequenceD_ilist, il: *Ilist, slc: *Slice) callconv(.c) *Ilist {
        return il.getslice(slc);
    }

    pub fn __reversed__(_: ?*ISequenceD_ilist, il: *Ilist) callconv(.c) *Iterator {
        return il.reversed();
    }
};

const CollectionD_ISequenceD_ilist = opaque {
    pub const c_name = "struct B_CollectionD_ISequenceD_ilist";

    pub fn __iter__(_: ?*CollectionD_ISequenceD_ilist, il: *Ilist) callconv(.c) *Iterator {
        return il.iter();
    }

    pub fn __fromiter__(_: ?*CollectionD_ISequenceD_ilist, wit: ?*Iterable, iterable: Word) callconv(.c) *Ilist {
        return Ilist.new(wit, iterable);
    }

    pub fn __len__(_: ?*CollectionD_ISequenceD_ilist, il: *Ilist) callconv(.c) i64 {
        return il.length;
    }
};

const TimesD_ISequenceD_ilist = opaque {
    pub const c_name = "struct B_TimesD_ISequenceD_ilist";

    pub fn __add__(_: ?*TimesD_ISequenceD_ilist, a: *Ilist, b: *Ilist) callconv(.c) *Ilist {
        return a.add(b);
    }

    pub fn __zero__(_: ?*TimesD_ISequenceD_ilist) callconv(.c) *Ilist {
        return Ilist.zero();
    }

    pub fn __mul__(_: ?*TimesD_ISequenceD_ilist, il: *Ilist, n: *common.Int) callconv(.c) *Ilist {
        return il.mul(n.val);
    }
};

// struct B_ContainerD_ilist
const ContainerD_ilist = extern struct {
    class: *Class,
    parents: [3]*anyopaque,
    elem: *Eq,

    pub const c_name = "struct B_ContainerD_ilist";
    pub const c_fields = .{ .parents = [_][]const u8{ "W_EqD_AD_Container", "", "" }, .elem = "W_EqD_AD_ContainerD_ilist" };

    pub fn __contains__(wit: *ContainerD_ilist, il: *Ilist, x: Word) callconv(.c) bool {
        return il.contains(wit.elem, x);
    }

    pub fn __containsnot__(wit: *ContainerD_ilist, il: *Ilist, x: Word) callconv(.c) bool {
        return !il.contains(wit.elem, x);
    }
};

// struct B_EqD_ilist
const EqD_ilist = extern struct {
    class: *Class,
    elem: *Eq,

    pub const c_name = "struct B_EqD_ilist";
    pub const c_fields = .{ .elem = "W_EqD_AD_EqD_ilist" };

    pub fn __eq__(wit: *EqD_ilist, a: *Ilist, b: *Ilist) callconv(.c) bool {
        return a.eq(b, wit.elem);
    }
};

// struct B_OrdD_ilist
const OrdD_ilist = extern struct {
    class: *Class,
    elem: *Ord,

    pub const c_name = "struct B_OrdD_ilist";
    pub const c_fields = .{ .elem = "W_OrdD_AD_OrdD_ilist" };

    pub fn __lt__(wit: *OrdD_ilist, a: *Ilist, b: *Ilist) callconv(.c) bool {
        return a.lt(b, wit.elem);
    }
};

const BoolD_ilist = opaque {
    pub const c_name = "struct B_BoolD_ilist";

    pub fn __bool__(_: ?*BoolD_ilist, il: *Ilist) callconv(.c) bool {
        return il.bool();
    }
};

// struct B_ShowD_ilist
const ShowD_ilist = extern struct {
    class: *Class,
    elem: *Show,

    pub const c_name = "struct B_ShowD_ilist";
    pub const c_fields = .{ .elem = "W_ShowD_AD_ShowD_ilist" };

    pub fn __str__(wit: *ShowD_ilist, il: *Ilist) callconv(.c) *Str {
        return il.text(wit.elem);
    }

    pub fn __repr__(wit: *ShowD_ilist, il: *Ilist) callconv(.c) *Str {
        return il.text(wit.elem);
    }
};

// What this file uses of C
pub const c = struct {
    pub extern var B_ilistG_methods: Class;
    pub extern var B_IteratorG_methods: Class;
    pub extern var B_CollectionD_ISequenceD_ilistG_instance: Iterable;
    pub extern var B_CollectionD_SequenceD_listG_instance: Iterable;
    pub extern const list_getitem_msg: Str;

    pub extern fn B_IndexError_raise(index: i64, message: ?*Str) noreturn;
    pub extern fn B_listG_new(wit: *Iterable, iterable: Word) *List;
    pub extern fn B_list_base_str(list: *ListBase, show: *Show) *Str;
    pub extern fn @"$FORMAT_len"(format: [*:0]const u8, nbytes: i64, ...) *Str;
    pub extern fn normalize_slice(slc: *Slice, len: i64, slen: *i64, start: *i64, stop: *i64, step: *i64) void;
    pub extern fn @"$val_serialize"(id: c_int, val: *anyopaque, state: *State) void;
    pub extern fn @"$val_deserialize"(state: *State) Word;
};

// What this file exports
pub const c_exports = .{
    .{ "B_ilistG_new", &Ilist.new },
    .{ "B_ilistD_", Ilist },
    .{ "B_ilist_iter", &Ilist.iter },
    .{ "B_ilist_reversed", &Ilist.reversed },
    .{ "B_ilist_run", &Ilist.run },
    .{ "B_ilist_contiguous", &Ilist.contiguous },
    .{ "B_ilist_bool", &Ilist.bool },
    .{ "B_ilist_getitem", &Ilist.getitem },
    .{ "B_ilist_getslice", &Ilist.getslice },
    .{ "B_ilist_add", &Ilist.add },
    .{ "B_ilist_mul", &Ilist.mul },
    .{ "B_ilist_zero", &Ilist.zero },
    .{ "B_ilist_str", &Ilist.text },
    .{ "B_IteratorD_ilistG_methods", &IteratorD_ilist.methods },
    .{ "B_ilist_iter_init", &IteratorD_ilist.start },
    .{ "B_FreezeD_listD_", FreezeD_list },
    .{ "B_ISequenceD_ilistD_", ISequenceD_ilist },
    .{ "B_CollectionD_ISequenceD_ilistD_", CollectionD_ISequenceD_ilist },
    .{ "B_TimesD_ISequenceD_ilistD_", TimesD_ISequenceD_ilist },
    .{ "B_ContainerD_ilistD_", ContainerD_ilist },
    .{ "B_EqD_ilistD_", EqD_ilist },
    .{ "B_OrdD_ilistD_", OrdD_ilist },
    .{ "B_BoolD_ilistD_", BoolD_ilist },
    .{ "B_ShowD_ilistD_", ShowD_ilist },
};

comptime {
    common.exportAll(@This());
}
