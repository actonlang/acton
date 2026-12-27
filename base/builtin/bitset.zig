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
};

// struct B_IteratorD_bitset in bitset.h
pub const Iterator = extern struct {
    class: *const IteratorClass,
    src: ?*Bitset,
    next: u64,

    pub const c_name = "struct B_IteratorD_bitset";
};

// struct B_IteratorD_bitsetG_class in bitset.h
const IteratorClass = extern struct {
    class: Class,
    __init__: *const fn (*Iterator, *Bitset) callconv(.c) void,
    __serialize__: *const fn (*Iterator, *State) callconv(.c) void,
    __deserialize__: *const fn (?*Iterator, *State) callconv(.c) *Iterator,
    __next__: *const fn (*Iterator, *Word) callconv(.c) bool,

    pub const c_name = "struct B_IteratorD_bitsetG_class";
    pub const c_fields = .{ .class = "" };
};

pub const c_values = .{
    .{ "ACTON_GC_KIND(struct B_bitset, B_bitsetG_GCFIELDS)", @backingInt(common.kindOf(Bitset)) },
    .{ "ACTON_GC_KIND(struct B_IteratorD_bitset, B_IteratorD_bitsetG_GCFIELDS)", @backingInt(common.kindOf(Iterator)) },
};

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

// B_bitset_element_error, which $bitsetD_U_add in bitset.h raises, as
// STATIC_EXCEPTION in exceptions.h makes it
const element_message = common.staticStr("bitset element outside universe");
var element_error: common.Exception = .{
    .class = &c.B_ValueErrorG_methods,
    .error_message = &element_message,
    .exception_show = &common.c.B_ShowD_BaseExceptionG_instance,
};

fn tooLarge() noreturn {
    common.raise(&c.B_ValueErrorG_methods, "bitset is too large");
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

fn alloc(capacity: i64) *Bitset {
    const self = common.cleared(Bitset, comptime common.kindOf(Bitset), &c.B_bitsetG_methods);
    initStorage(self, capacity);
    return self;
}

fn addIterable(self: *Bitset, wit: ?*Iterable, iterable: Word) void {
    if (iterable == null) return;
    const it = wit.?.iter(iterable);
    while (it.next()) |value| self.add(@as(*common.Int, @ptrCast(@alignCast(value.?))).val);
}

fn new(wit: ?*Iterable, capacity: i64, iterable: Word) callconv(.c) *Bitset {
    const self = common.cleared(Bitset, comptime common.kindOf(Bitset), &c.B_bitsetG_methods);
    _ = init(self, wit, capacity, iterable);
    return self;
}

fn init(self: *Bitset, wit: ?*Iterable, capacity: i64, iterable: Word) callconv(.c) ?*NoneType {
    initStorage(self, capacity);
    addIterable(self, wit, iterable);
    return null;
}

// bitset.full(): the bitset of every int from 0 to capacity less one
fn full(capacity: i64) callconv(.c) *Bitset {
    const self = alloc(capacity);
    const words = self.words();
    if (words.len > 0) {
        @memset(words, std.math.maxInt(u64));
        words[words.len - 1] &= tailMask(capacity);
    }
    self.count = capacity;
    return self;
}

fn capacityOf(self: *Bitset) callconv(.c) i64 {
    return self.capacity;
}

fn isTrue(self: *Bitset) callconv(.c) bool {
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

// Set operations //////////////////////////////////////////////////////////////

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

fn binary(comptime op: Op, left: *Bitset, right: *Bitset) *Bitset {
    const capacity = resultCapacity(op, left.capacity, right.capacity);
    const result = alloc(capacity);
    const words = result.words();
    for (words, 0..) |*w, i| w.* = apply(op, left.wordAt(i), right.wordAt(i));
    if (words.len > 0) words[words.len - 1] &= tailMask(capacity);
    result.recount();
    return result;
}

// Gives self a new capacity, in new memory. Elements past a smaller capacity
// are dropped. The cost is proportional to the new capacity.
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

// An in-place operation changes left and gives it the capacity that the
// binary operation gives its result. Its cost is proportional to the
// smaller of the two capacities, or to the capacity of right when left grows
// to it.
fn inPlace(comptime op: Op, left: *Bitset, right: *Bitset) *Bitset {
    const capacity = resultCapacity(op, left.capacity, right.capacity);
    if (capacity != left.capacity) setCapacity(left, capacity);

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

// Whether every element of left is in right
fn subset(left: *Bitset, right: *Bitset) bool {
    for (left.words(), 0..) |a, i| {
        if (a & ~right.wordAt(i) != 0) return false;
    }
    return true;
}

// Serialization ///////////////////////////////////////////////////////////////

// BITSET_ID is above ITEM_ID, so the generic serializer has written the
// header of the object and recorded self for back references already. The
// row holds the capacity and the words.
fn serializeBitset(self: *Bitset, state: *State) callconv(.c) void {
    const words = self.words();
    if (words.len > std.math.maxInt(c_int) - 1) tooLarge();
    const row = c.@"$add_header"(serial_id, @intCast(words.len + 1), state);
    const blob = row.blob();
    blob[0] = @ptrFromInt(@as(usize, @bitCast(self.capacity)));
    if (words.len > 0) @memcpy(@as([*]u64, @ptrCast(blob + 1))[0..words.len], words);
}

// The generic deserializer has read the header of the object. The object is
// registered under its row before the row of its words is read.
fn deserializeBitset(restored: ?*Bitset, state: *State) callconv(.c) *Bitset {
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

    initStorage(self, capacity);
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

// Iterators ///////////////////////////////////////////////////////////////////

// The elements in increasing order
// it.next, loaded on its own. A load of it as a pair with src, which LLVM
// would make, waits for the store of next by the call before, as a store
// does not forward to a wider load.
inline fn position(it: *Iterator) u64 {
    return @as(*const volatile u64, &it.next).*;
}

fn next(it: *Iterator, out: *Word) callconv(.c) bool {
    const src = it.src.?;
    const elem = src.find(position(it), @intCast(src.capacity)) orelse return false;
    it.next = @as(u64, @intCast(elem)) + 1;
    out.* = int.boxed(elem);
    return true;
}

fn initIterator(it: *Iterator, src: *Bitset) callconv(.c) void {
    it.src = src;
    it.next = 0;
}

fn newIterator(src: *Bitset) callconv(.c) *Iterator {
    const it = common.cleared(Iterator, comptime common.kindOf(Iterator), &iterator_methods);
    initIterator(it, src);
    return it;
}

fn serializeIterator(it: *Iterator, state: *State) callconv(.c) void {
    common.stepSerialize(it.src, state);
    common.stepSerialize(int.boxed(it.next), state);
}

fn deserializeIterator(restored: ?*Iterator, state: *State) callconv(.c) *Iterator {
    const it = restored orelse it: {
        const it = common.cleared(Iterator, comptime common.kindOf(Iterator), &iterator_methods);
        serialize.register(it, state);
        break :it it;
    };
    wbar.store(&it.src, @ptrCast(@alignCast(common.stepDeserialize(state))));
    it.next = int.value(u64, common.stepDeserialize(state).?);
    return it;
}

var iterator_methods: IteratorClass = .{
    .class = .{ .name = "B_IteratorD_bitset", .descriptor = common.descriptor(Iterator), .superclass = &c.B_IteratorG_methods },
    .__init__ = &initIterator,
    .__serialize__ = &serializeIterator,
    .__deserialize__ = &deserializeIterator,
    .__next__ = &next,
};

// Witnesses ///////////////////////////////////////////////////////////////////

// B_SetD_bitset, which keeps the boxed protocol ABI. The operations on a
// bitset of a known type use the raw functions of bitset.h.
const Set = struct {
    const W = common.Opaque("struct B_SetD_bitset");

    pub fn __iter__(_: ?*W, self: *Bitset) callconv(.c) *common.Iterator {
        return @ptrCast(newIterator(self));
    }

    // The bitset of the ints of iterable, with the capacity that the largest
    // needs
    pub fn __fromiter__(_: ?*W, iter_wit: ?*Iterable, iterable: Word) callconv(.c) *Bitset {
        const values = c.B_listG_new(iter_wit, iterable);
        const elems: []Word = if (values.length == 0) &.{} else values.data.?[0..@intCast(values.length)];
        var maximum: i64 = -1;
        for (elems) |v| {
            const elem = @as(*common.Int, @ptrCast(@alignCast(v.?))).val;
            if (elem < 0) common.c.@"$RAISE"(&element_error);
            maximum = @max(maximum, elem);
        }
        if (maximum == std.math.maxInt(i64)) tooLarge();
        const result = alloc(maximum + 1);
        for (elems) |v| result.add(@as(*common.Int, @ptrCast(@alignCast(v.?))).val);
        return result;
    }

    pub fn __len__(_: ?*W, self: *Bitset) callconv(.c) i64 {
        return self.count;
    }

    pub fn __contains__(_: ?*W, self: *Bitset, elem: *common.Int) callconv(.c) bool {
        return self.contains(elem.val);
    }

    pub fn __containsnot__(_: ?*W, self: *Bitset, elem: *common.Int) callconv(.c) bool {
        return !self.contains(elem.val);
    }

    pub fn isdisjoint(_: ?*W, left: *Bitset, right: *Bitset) callconv(.c) bool {
        const n = wordCount(@min(left.capacity, right.capacity));
        for (0..n) |i| {
            if (left.data.?[i] & right.data.?[i] != 0) return false;
        }
        return true;
    }

    pub fn add(_: ?*W, self: *Bitset, elem: *common.Int) callconv(.c) ?*NoneType {
        self.add(elem.val);
        return null;
    }

    pub fn discard(_: ?*W, self: *Bitset, elem: *common.Int) callconv(.c) ?*NoneType {
        self.discard(elem.val);
        return null;
    }

    // Removes and returns an element: the first from the cursor on, or from
    // the start if there is none after the cursor
    pub fn pop(_: ?*W, self: *Bitset) callconv(.c) *common.Int {
        if (self.count == 0) emptyPop();
        const capacity: u64 = @intCast(self.capacity);
        const begin = if (self.pop_cursor < capacity) self.pop_cursor else 0;
        const elem = self.find(begin, capacity) orelse self.find(0, begin) orelse emptyPop();
        self.assign(elem, false);
        self.pop_cursor = @as(u64, @intCast(elem)) + 1;
        if (self.pop_cursor >= capacity) self.pop_cursor = 0;
        return @ptrCast(@alignCast(int.boxed(elem)));
    }

    pub fn update(_: ?*W, self: *Bitset, iter_wit: ?*Iterable, iterable: Word) callconv(.c) ?*NoneType {
        addIterable(self, iter_wit, iterable);
        return null;
    }

    fn emptyPop() noreturn {
        common.raise(&c.B_ValueErrorG_methods, "pop from an empty bitset");
    }
};

// B_OrdD_SetD_bitset: order by inclusion, whatever the capacities
const Ord = struct {
    const W = common.Opaque("struct B_OrdD_SetD_bitset");

    pub fn __eq__(_: ?*W, left: *Bitset, right: *Bitset) callconv(.c) bool {
        return left.count == right.count and subset(left, right);
    }

    pub fn __lt__(_: ?*W, left: *Bitset, right: *Bitset) callconv(.c) bool {
        return left.count < right.count and subset(left, right);
    }
};

// B_LogicalD_SetD_bitset
const Logical = struct {
    const W = common.Opaque("struct B_LogicalD_SetD_bitset");

    pub fn __and__(_: ?*W, left: *Bitset, right: *Bitset) callconv(.c) *Bitset {
        return binary(.intersection, left, right);
    }

    pub fn __or__(_: ?*W, left: *Bitset, right: *Bitset) callconv(.c) *Bitset {
        return binary(.@"union", left, right);
    }

    pub fn __xor__(_: ?*W, left: *Bitset, right: *Bitset) callconv(.c) *Bitset {
        return binary(.xor, left, right);
    }

    pub fn __iand__(_: ?*W, left: *Bitset, right: *Bitset) callconv(.c) *Bitset {
        return inPlace(.intersection, left, right);
    }

    pub fn __ior__(_: ?*W, left: *Bitset, right: *Bitset) callconv(.c) *Bitset {
        return inPlace(.@"union", left, right);
    }

    pub fn __ixor__(_: ?*W, left: *Bitset, right: *Bitset) callconv(.c) *Bitset {
        return inPlace(.xor, left, right);
    }
};

// B_MinusD_SetD_bitset
const Minus = struct {
    const W = common.Opaque("struct B_MinusD_SetD_bitset");

    pub fn __sub__(_: ?*W, left: *Bitset, right: *Bitset) callconv(.c) *Bitset {
        return binary(.difference, left, right);
    }

    pub fn __isub__(_: ?*W, left: *Bitset, right: *Bitset) callconv(.c) *Bitset {
        return inPlace(.difference, left, right);
    }
};

// B_ShowD_bitset
const Show = struct {
    const W = common.Opaque("struct B_ShowD_bitset");

    pub fn __str__(_: ?*W, self: *Bitset) callconv(.c) *Str {
        return text(self);
    }

    pub fn __repr__(_: ?*W, self: *Bitset) callconv(.c) *Str {
        return text(self);
    }
};

// B_BoolD_bitset
const BoolWitness = struct {
    const W = common.Opaque("struct B_BoolD_bitset");

    pub fn __bool__(_: ?*W, self: *Bitset) callconv(.c) bool {
        return isTrue(self);
    }
};

// What this file exports
pub const c_exports = .{
    .{ "B_bitsetG_new", &new },
    .{ "B_bitsetD___init__", &init },
    .{ "B_bitsetD_full", &full },
    .{ "B_bitsetD_capacity", &capacityOf },
    .{ "B_bitsetD___serialize__", &serializeBitset },
    .{ "B_bitsetD___deserialize__", &deserializeBitset },
    .{ "B_bitset_element_error", &element_error },
    .{ "B_bitset_bool", &isTrue },
    .{ "B_bitset_str", &text },
    .{ "B_bitset_repr", &text },
    .{ "B_IteratorD_bitsetG_methods", &iterator_methods },
    .{ "B_IteratorD_bitsetG_new", &newIterator },
    .{ "B_SetD_bitsetD_", Set },
    .{ "B_OrdD_SetD_bitsetD_", Ord },
    .{ "B_LogicalD_SetD_bitsetD_", Logical },
    .{ "B_MinusD_SetD_bitsetD_", Minus },
    .{ "B_ShowD_bitsetD_", Show },
    .{ "B_BoolD_bitsetD_", BoolWitness },
};

comptime {
    common.exportAll(c_exports);
}
