// The builtin bitset: a set of the ints from 0 to its capacity less one, a
// bit for each, packed 64 to a word, that keeps the number of its elements.
// Its constructor and __init__, serialization, str, truth, its iterator and
// the methods of its witnesses.
//
// bitset.h is what C sees of it: the structs and what generated C inlines,
// membership, add, discard, the length and the start of a for loop, and the
// declarations of what this file exports. ../c_checks.zig checks them
// against the Zig code. The witness methods here do what the inline
// functions of bitset.h do: keep the two in step.
//
// A raise longjmps out of the Zig frames that called it. Zig knows nothing of
// that, so no defer or errdefer may wait in a function that can raise.

const std = @import("std");
const common = @import("common.zig");
const registration = @import("registration.zig");
const serialize = @import("serialize.zig");
const int = @import("int.zig");
const wbar = @import("../rts/wbar.zig");

const Word = common.Word;
const Class = common.Class;
const Str = common.Str;
const State = common.State;
const Row = common.Row;
const Iterable = common.Iterable;
const NoneType = common.Opaque("struct B_NoneType");
const ListBase = common.Opaque("struct B_list_base");

const serial_id = registration.id("BITSET_ID");

pub const c_values = .{
    .{ "ACTON_GC_KIND(struct B_bitset, B_bitsetG_GCFIELDS)", @backingInt(common.kindOf(Bitset)) },
    .{ "ACTON_GC_KIND(struct B_IteratorD_bitset, B_IteratorD_bitsetG_GCFIELDS)", @backingInt(common.kindOf(IteratorD_bitset)) },
};

// struct B_bitset in bitset.h. Element i is bit i % 64 of word i / 64 of
// data. The bits of the last word past capacity are 0.
pub const Bitset = extern struct {
    class: *Class,
    data: ?[*]u64,
    capacity: i64,
    // The number of elements
    count: i64,
    // Where pop looks first
    pop_cursor: u64,

    pub const c_name = "struct B_bitset";

    fn new(wit: ?*Iterable, capacity: i64, iterable: Word) callconv(.c) *Bitset {
        const self = common.cleared(Bitset, comptime common.kindOf(Bitset), &c.B_bitsetG_methods);
        _ = self.__init__(wit, capacity, iterable);
        return self;
    }

    pub fn __init__(self: *Bitset, wit: ?*Iterable, capacity: i64, iterable: Word) callconv(.c) ?*NoneType {
        self.initStorage(capacity);
        self.addIterable(wit, iterable);
        return null;
    }

    fn alloc(capacity: i64) *Bitset {
        const self = common.cleared(Bitset, comptime common.kindOf(Bitset), &c.B_bitsetG_methods);
        self.initStorage(capacity);
        return self;
    }

    // Makes self empty, with room for capacity. The --db restore initializes a
    // bitset that an earlier pass allocated, so the store of data has the
    // barrier.
    fn initStorage(self: *Bitset, capacity: i64) void {
        if (capacity < 0)
            common.raise(&c.B_ValueErrorG_methods, "bitset capacity must be non-negative");
        const n = wordCount(capacity);
        if (n > std.math.maxInt(usize) / @sizeOf(u64)) tooLarge();

        self.capacity = capacity;
        self.count = 0;
        self.pop_cursor = 0;
        if (n == 0) {
            self.data = null;
            return;
        }
        const data = common.pointerFree(u64, n);
        wbar.store(&self.data, data.ptr);
        @memset(data, 0);
    }

    fn addIterable(self: *Bitset, wit: ?*Iterable, iterable: Word) void {
        if (iterable == null) return;
        const it = wit.?.iter(iterable);
        while (it.next()) |value| self.add(@as(*common.Int, @ptrCast(@alignCast(value.?))).val);
    }

    // The bitset of every int from 0 to capacity less one
    pub fn full(capacity: i64) callconv(.c) *Bitset {
        const self = alloc(capacity);
        const ws = self.words();
        if (ws.len > 0) {
            @memset(ws, std.math.maxInt(u64));
            ws[ws.len - 1] &= tailMask(capacity);
        }
        self.count = capacity;
        return self;
    }

    fn capacityOf(self: *Bitset) callconv(.c) i64 {
        return self.capacity;
    }

    fn words(self: *Bitset) []u64 {
        const n = wordCount(self.capacity);
        return if (n == 0) &.{} else self.data.?[0..n];
    }

    // Whether elem is in self
    fn contains(self: *Bitset, elem: i64) bool {
        if (elem < 0 or elem >= self.capacity) return false;
        const b: u64 = @intCast(elem);
        return (self.data.?[b >> 6] >> @intCast(b & 63)) & 1 != 0;
    }

    // Makes elem, which is in the universe, an element or not, and keeps
    // count
    fn assign(self: *Bitset, elem: i64, value: bool) void {
        const b: u64 = @intCast(elem);
        const word = &self.data.?[b >> 6];
        const mask = @as(u64, 1) << @intCast(b & 63);
        if ((word.* & mask != 0) == value) return;
        if (value) word.* |= mask else word.* &= ~mask;
        self.count += if (value) 1 else -1;
    }

    // $bitsetD_U_add in bitset.h
    fn add(self: *Bitset, elem: i64) void {
        if (elem < 0 or elem >= self.capacity) common.c.@"$RAISE"(&element_error);
        self.assign(elem, true);
    }

    // $bitsetD_U_discard in bitset.h
    fn discard(self: *Bitset, elem: i64) void {
        if (elem >= 0 and elem < self.capacity) self.assign(elem, false);
    }

    fn recount(self: *Bitset) void {
        self.count = 0;
        for (self.words()) |w| self.count += @popCount(w);
    }

    // The least element from begin up to end
    fn find(self: *Bitset, begin: u64, end: u64) ?i64 {
        if (begin >= end) return null;
        const first = begin >> 6;
        const last = (end - 1) >> 6;
        var i = first;
        while (i <= last) : (i += 1) {
            var bits = self.data.?[i];
            if (i == first) bits &= @as(u64, std.math.maxInt(u64)) << @intCast(begin & 63);
            if (i == last and end & 63 != 0) bits &= (@as(u64, 1) << @intCast(end & 63)) - 1;
            if (bits != 0) return @intCast((i << 6) + @ctz(bits));
        }
        return null;
    }

    fn wordAt(self: *Bitset, i: usize) u64 {
        return if (i < wordCount(self.capacity)) self.data.?[i] else 0;
    }

    fn @"bool"(self: *Bitset) callconv(.c) bool {
        return self.count != 0;
    }

    // "bitset(capacity, [elements])"
    fn text(self: *Bitset) callconv(.c) *Str {
        const elements = c.B_listD_new(self.count);
        var from: u64 = 0;
        while (self.find(from, @intCast(self.capacity))) |elem| {
            _ = c.B_list_base_append(@ptrCast(elements), c.B_int_repr(@ptrCast(@alignCast(int.boxed(elem)))));
            from = @as(u64, @intCast(elem)) + 1;
        }
        const joined = c.B_strD_join_par('[', elements, ']');
        const values = if (joined.bytes != null) joined else c.actStrFlatten(joined);
        return common.c.@"$FORMAT"("bitset(%lld, %.*s)", @as(c_longlong, self.capacity), @as(c_int, @intCast(values.nbytes)), values.bytes.?);
    }

    // Whether every element of left is in right
    fn subset(left: *Bitset, right: *Bitset) bool {
        for (left.words(), 0..) |a, i| {
            if (a & ~right.wordAt(i) != 0) return false;
        }
        return true;
    }

    fn binary(comptime op: Op, left: *Bitset, right: *Bitset) *Bitset {
        const capacity = resultCapacity(op, left.capacity, right.capacity);
        const result = alloc(capacity);
        const ws = result.words();
        for (ws, 0..) |*w, i| w.* = apply(op, left.wordAt(i), right.wordAt(i));
        if (ws.len > 0) ws[ws.len - 1] &= tailMask(capacity);
        result.recount();
        return result;
    }

    // An in-place operation changes left and gives it the capacity that the
    // binary operation gives its result. Its cost is proportional to the
    // smaller of the two capacities, or to the capacity of right when left
    // grows to it.
    fn inPlace(comptime op: Op, left: *Bitset, right: *Bitset) *Bitset {
        const capacity = resultCapacity(op, left.capacity, right.capacity);
        if (capacity != left.capacity) left.setCapacity(capacity);

        const n = wordCount(@min(left.capacity, right.capacity));
        var count = left.count;
        for (0..n) |i| {
            const a = left.data.?[i];
            const r = apply(op, a, right.data.?[i]);
            left.data.?[i] = r;
            count += @as(i64, @popCount(r)) - @popCount(a);
        }
        left.count = count;
        return left;
    }

    // Gives self a new capacity, in new memory. Elements past a smaller
    // capacity are dropped. The cost is proportional to the new capacity.
    fn setCapacity(self: *Bitset, capacity: i64) void {
        const shrinks = capacity < self.capacity;
        const old_words = wordCount(self.capacity);
        const new_words = wordCount(capacity);
        var data: ?[*]u64 = null;
        if (new_words > 0) {
            const kept = @min(old_words, new_words);
            const d = common.pointerFree(u64, new_words);
            if (kept > 0) @memcpy(d[0..kept], self.data.?[0..kept]);
            @memset(d[kept..], 0);
            d[new_words - 1] &= tailMask(capacity);
            data = d.ptr;
        }
        wbar.store(&self.data, data);
        self.capacity = capacity;
        if (shrinks) self.recount();
    }

    // BITSET_ID is above ITEM_ID, so the generic serializer has written the
    // header of the object and recorded self for back references already. The
    // row holds the capacity and the words.
    pub fn __serialize__(self: *Bitset, state: *State) callconv(.c) void {
        const ws = self.words();
        if (ws.len > std.math.maxInt(c_int) - 1) tooLarge();
        const row = c.@"$add_header"(serial_id, @intCast(ws.len + 1), state);
        const blob = row.blob();
        blob[0] = @ptrFromInt(@as(usize, @bitCast(self.capacity)));
        if (ws.len > 0) @memcpy(@as([*]u64, @ptrCast(blob + 1))[0..ws.len], ws);
    }

    // The generic deserializer has read the header of the object. The object is
    // registered under its row before the row of its words is read.
    pub fn __deserialize__(restored: ?*Bitset, state: *State) callconv(.c) *Bitset {
        const self = if (restored) |r| r: {
            r.class = &c.B_bitsetG_methods;
            break :r r;
        } else self: {
            const b = common.cleared(Bitset, comptime common.kindOf(Bitset), &c.B_bitsetG_methods);
            serialize.register(b, state);
            break :self b;
        };

        const row = state.row orelse invalid();
        if (row.class_id != serial_id or row.blob_size < 1) invalid();
        state.row = row.next;
        state.row_no += 1;

        const capacity: i64 = @bitCast(@intFromPtr(row.blob()[0]));
        if (capacity < 0) invalid();
        const n = wordCount(capacity);
        if (n > std.math.maxInt(c_int) - 1 or row.blob_size != n + 1) invalid();

        self.initStorage(capacity);
        if (n > 0) {
            const data = self.data.?[0..n];
            @memcpy(data, @as([*]const u64, @ptrCast(row.blob() + 1))[0..n]);
            data[n - 1] &= tailMask(capacity);
            self.recount();
        }
        return self;
    }

    fn invalid() noreturn {
        common.raise(&c.B_ValueErrorG_methods, "invalid serialized bitset");
    }

    var element_error: common.Exception = .{
        .class = &c.B_ValueErrorG_methods,
        .error_message = &element_message,
        .exception_show = &common.c.B_ShowD_BaseExceptionG_instance,
    };

    // B_bitset_element_error, which $bitsetD_U_add in bitset.h raises, as
    // STATIC_EXCEPTION in exceptions.h makes it
    const element_message = common.staticStr("bitset element outside universe");
};

// struct B_IteratorD_bitset in bitset.h
pub const IteratorD_bitset = extern struct {
    class: *const IteratorClass,
    src: ?*Bitset,
    next: u64,

    pub const c_name = "struct B_IteratorD_bitset";

    fn new(src: *Bitset) callconv(.c) *IteratorD_bitset {
        const it = common.cleared(IteratorD_bitset, comptime common.kindOf(IteratorD_bitset), &methods);
        it.__init__(src);
        return it;
    }

    fn __init__(it: *IteratorD_bitset, src: *Bitset) callconv(.c) void {
        it.src = src;
        it.next = 0;
    }

    // The elements in increasing order
    fn __next__(it: *IteratorD_bitset, out: *Word) callconv(.c) bool {
        const src = it.src.?;
        const elem = src.find(it.position(), @intCast(src.capacity)) orelse return false;
        it.next = @as(u64, @intCast(elem)) + 1;
        out.* = int.boxed(elem);
        return true;
    }

    // it.next, loaded on its own. A load of it as a pair with src, which LLVM
    // would make, waits for the store of next by the call before, as a store
    // does not forward to a wider load.
    inline fn position(it: *IteratorD_bitset) u64 {
        return @as(*const volatile u64, &it.next).*;
    }

    fn __serialize__(it: *IteratorD_bitset, state: *State) callconv(.c) void {
        common.stepSerialize(it.src, state);
        common.stepSerialize(int.boxed(it.next), state);
    }

    fn __deserialize__(restored: ?*IteratorD_bitset, state: *State) callconv(.c) *IteratorD_bitset {
        const it = restored orelse it: {
            const it = common.cleared(IteratorD_bitset, comptime common.kindOf(IteratorD_bitset), &methods);
            serialize.register(it, state);
            break :it it;
        };
        wbar.store(&it.src, @ptrCast(@alignCast(common.stepDeserialize(state))));
        it.next = int.value(u64, common.stepDeserialize(state).?);
        return it;
    }

    var methods: IteratorClass = .{
        .class = .{ .name = "B_IteratorD_bitset", .descriptor = common.descriptor(IteratorD_bitset), .superclass = &c.B_IteratorG_methods },
        .__init__ = &__init__,
        .__serialize__ = &__serialize__,
        .__deserialize__ = &__deserialize__,
        .__next__ = &__next__,
    };
};

// struct B_IteratorD_bitsetG_class in bitset.h
const IteratorClass = extern struct {
    class: Class,
    __init__: *const fn (*IteratorD_bitset, *Bitset) callconv(.c) void,
    __serialize__: *const fn (*IteratorD_bitset, *State) callconv(.c) void,
    __deserialize__: *const fn (?*IteratorD_bitset, *State) callconv(.c) *IteratorD_bitset,
    __next__: *const fn (*IteratorD_bitset, *Word) callconv(.c) bool,

    pub const c_name = "struct B_IteratorD_bitsetG_class";
    pub const c_fields = .{ .class = "" };
};

// The boxed protocol ABI. The operations on a bitset of a known type use the
// raw functions of bitset.h.
const SetD_bitset = opaque {
    pub const c_name = "struct B_SetD_bitset";

    pub fn __iter__(_: ?*SetD_bitset, self: *Bitset) callconv(.c) *common.Iterator {
        return @ptrCast(IteratorD_bitset.new(self));
    }

    // The bitset of the ints of iterable, with the capacity that the largest
    // needs
    pub fn __fromiter__(_: ?*SetD_bitset, iter_wit: ?*Iterable, iterable: Word) callconv(.c) *Bitset {
        const values = c.B_listG_new(iter_wit, iterable);
        const elems: []Word = if (values.length == 0) &.{} else values.data.?[0..@intCast(values.length)];
        var maximum: i64 = -1;
        for (elems) |v| {
            const elem = @as(*common.Int, @ptrCast(@alignCast(v.?))).val;
            if (elem < 0) common.c.@"$RAISE"(&Bitset.element_error);
            maximum = @max(maximum, elem);
        }
        if (maximum == std.math.maxInt(i64)) tooLarge();
        const result = Bitset.alloc(maximum + 1);
        for (elems) |v| result.add(@as(*common.Int, @ptrCast(@alignCast(v.?))).val);
        return result;
    }

    pub fn __len__(_: ?*SetD_bitset, self: *Bitset) callconv(.c) i64 {
        return self.count;
    }

    pub fn __contains__(_: ?*SetD_bitset, self: *Bitset, elem: *common.Int) callconv(.c) bool {
        return self.contains(elem.val);
    }

    pub fn __containsnot__(_: ?*SetD_bitset, self: *Bitset, elem: *common.Int) callconv(.c) bool {
        return !self.contains(elem.val);
    }

    pub fn isdisjoint(_: ?*SetD_bitset, left: *Bitset, right: *Bitset) callconv(.c) bool {
        const n = wordCount(@min(left.capacity, right.capacity));
        for (0..n) |i| {
            if (left.data.?[i] & right.data.?[i] != 0) return false;
        }
        return true;
    }

    pub fn add(_: ?*SetD_bitset, self: *Bitset, elem: *common.Int) callconv(.c) ?*NoneType {
        self.add(elem.val);
        return null;
    }

    pub fn discard(_: ?*SetD_bitset, self: *Bitset, elem: *common.Int) callconv(.c) ?*NoneType {
        self.discard(elem.val);
        return null;
    }

    // Removes and returns an element: the first from the cursor on, or from
    // the start if there is none after the cursor
    pub fn pop(_: ?*SetD_bitset, self: *Bitset) callconv(.c) *common.Int {
        if (self.count == 0) emptyPop();
        const capacity: u64 = @intCast(self.capacity);
        const begin = if (self.pop_cursor < capacity) self.pop_cursor else 0;
        const elem = self.find(begin, capacity) orelse self.find(0, begin) orelse emptyPop();
        self.assign(elem, false);
        self.pop_cursor = @as(u64, @intCast(elem)) + 1;
        if (self.pop_cursor >= capacity) self.pop_cursor = 0;
        return @ptrCast(@alignCast(int.boxed(elem)));
    }

    pub fn update(_: ?*SetD_bitset, self: *Bitset, iter_wit: ?*Iterable, iterable: Word) callconv(.c) ?*NoneType {
        self.addIterable(iter_wit, iterable);
        return null;
    }

    fn emptyPop() noreturn {
        common.raise(&c.B_ValueErrorG_methods, "pop from an empty bitset");
    }
};

// Order by inclusion, whatever the capacities
const OrdD_SetD_bitset = opaque {
    pub const c_name = "struct B_OrdD_SetD_bitset";

    pub fn __eq__(_: ?*OrdD_SetD_bitset, left: *Bitset, right: *Bitset) callconv(.c) bool {
        return left.count == right.count and left.subset(right);
    }

    pub fn __lt__(_: ?*OrdD_SetD_bitset, left: *Bitset, right: *Bitset) callconv(.c) bool {
        return left.count < right.count and left.subset(right);
    }
};

const LogicalD_SetD_bitset = opaque {
    pub const c_name = "struct B_LogicalD_SetD_bitset";

    pub fn __and__(_: ?*LogicalD_SetD_bitset, left: *Bitset, right: *Bitset) callconv(.c) *Bitset {
        return Bitset.binary(.intersection, left, right);
    }

    pub fn __or__(_: ?*LogicalD_SetD_bitset, left: *Bitset, right: *Bitset) callconv(.c) *Bitset {
        return Bitset.binary(.@"union", left, right);
    }

    pub fn __xor__(_: ?*LogicalD_SetD_bitset, left: *Bitset, right: *Bitset) callconv(.c) *Bitset {
        return Bitset.binary(.xor, left, right);
    }

    pub fn __iand__(_: ?*LogicalD_SetD_bitset, left: *Bitset, right: *Bitset) callconv(.c) *Bitset {
        return Bitset.inPlace(.intersection, left, right);
    }

    pub fn __ior__(_: ?*LogicalD_SetD_bitset, left: *Bitset, right: *Bitset) callconv(.c) *Bitset {
        return Bitset.inPlace(.@"union", left, right);
    }

    pub fn __ixor__(_: ?*LogicalD_SetD_bitset, left: *Bitset, right: *Bitset) callconv(.c) *Bitset {
        return Bitset.inPlace(.xor, left, right);
    }
};

const MinusD_SetD_bitset = opaque {
    pub const c_name = "struct B_MinusD_SetD_bitset";

    pub fn __sub__(_: ?*MinusD_SetD_bitset, left: *Bitset, right: *Bitset) callconv(.c) *Bitset {
        return Bitset.binary(.difference, left, right);
    }

    pub fn __isub__(_: ?*MinusD_SetD_bitset, left: *Bitset, right: *Bitset) callconv(.c) *Bitset {
        return Bitset.inPlace(.difference, left, right);
    }
};

const ShowD_bitset = opaque {
    pub const c_name = "struct B_ShowD_bitset";

    pub fn __str__(_: ?*ShowD_bitset, self: *Bitset) callconv(.c) *Str {
        return self.text();
    }

    pub fn __repr__(_: ?*ShowD_bitset, self: *Bitset) callconv(.c) *Str {
        return self.text();
    }
};

const BoolD_bitset = opaque {
    pub const c_name = "struct B_BoolD_bitset";

    pub fn __bool__(_: ?*BoolD_bitset, self: *Bitset) callconv(.c) bool {
        return self.bool();
    }
};

const Op = enum { @"union", intersection, difference, xor };

inline fn apply(comptime op: Op, a: u64, b: u64) u64 {
    return switch (op) {
        .@"union" => a | b,
        .intersection => a & b,
        .difference => a & ~b,
        .xor => a ^ b,
    };
}

// The capacity of the result of op: the smaller for an intersection, that
// of left for a difference, otherwise the larger
fn resultCapacity(comptime op: Op, left: i64, right: i64) i64 {
    return switch (op) {
        .intersection => @min(left, right),
        .difference => left,
        .@"union", .xor => @max(left, right),
    };
}

// The words of capacity bits
fn wordCount(capacity: i64) usize {
    return @intCast((@as(u64, @bitCast(capacity)) + 63) / 64);
}

// The bits of the last word of capacity bits that are in use
fn tailMask(capacity: i64) u64 {
    const used: u6 = @intCast(@as(u64, @bitCast(capacity)) & 63);
    return if (used == 0) std.math.maxInt(u64) else (@as(u64, 1) << used) - 1;
}

fn tooLarge() noreturn {
    common.raise(&c.B_ValueErrorG_methods, "bitset is too large");
}

// What this file uses of C
pub const c = struct {
    pub extern var B_bitsetG_methods: Class;
    pub extern var B_IteratorG_methods: Class;
    pub extern var B_ValueErrorG_methods: Class;

    pub extern fn @"$add_header"(class_id: c_int, blob_size: i64, state: *State) *Row;
    pub extern fn B_listG_new(wit: ?*Iterable, iterable: Word) *common.List;
    pub extern fn B_listD_new(capacity: i64) *common.List;
    pub extern fn B_list_base_append(list: *ListBase, elem: Word) ?*NoneType;
    pub extern fn B_strD_join_par(lpar: c_char, elems: *common.List, rpar: c_char) *Str;
    pub extern fn actStrFlatten(s: *Str) *Str;
    pub extern fn B_int_repr(x: *common.Int) *Str;
};

// What this file exports
pub const c_exports = .{
    .{ "B_bitsetG_new", &Bitset.new },
    .{ "B_bitsetD_", Bitset },
    .{ "B_bitsetD_capacity", &Bitset.capacityOf },
    .{ "B_bitset_element_error", &Bitset.element_error },
    .{ "B_bitset_bool", &Bitset.bool },
    .{ "B_bitset_str", &Bitset.text },
    .{ "B_bitset_repr", &Bitset.text },
    .{ "B_IteratorD_bitsetG_methods", &IteratorD_bitset.methods },
    .{ "B_IteratorD_bitsetG_new", &IteratorD_bitset.new },
    .{ "B_SetD_bitsetD_", SetD_bitset },
    .{ "B_OrdD_SetD_bitsetD_", OrdD_SetD_bitset },
    .{ "B_LogicalD_SetD_bitsetD_", LogicalD_SetD_bitset },
    .{ "B_MinusD_SetD_bitsetD_", MinusD_SetD_bitset },
    .{ "B_ShowD_bitsetD_", ShowD_bitset },
    .{ "B_BoolD_bitsetD_", BoolD_bitset },
};

comptime {
    common.exportAll(@This());
}
