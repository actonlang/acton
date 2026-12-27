// The builtin bitarray: an array of bools of fixed length, packed 64 to a
// word, that keeps the number of its true bits. Its constructor and
// __init__, serialization, str, truth, its iterator and the methods of its
// witnesses.
//
// bitarray.h is what C sees of it: the structs and what generated C inlines,
// the checked element access, the length and the start of a for loop, and
// the declarations of what this file exports. ../c_checks.zig checks them
// against the Zig code. The witness methods here do what the inline
// functions of bitarray.h do: keep the two in step.
//
// A raise longjmps out of the Zig frames that called it. Zig knows nothing of
// that, so no defer or errdefer may wait in a function that can raise.

const std = @import("std");
const common = @import("common.zig");
const registration = @import("registration.zig");
const serialize = @import("serialize.zig");
const exceptions = @import("exceptions.zig");
const class_hierarchy = @import("class_hierarchy.zig");
const int = @import("int.zig");
const boolean = @import("bool.zig");
const wbar = @import("../rts/wbar.zig");

const Word = common.Word;
const Class = common.Class;
const Str = common.Str;
const State = common.State;
const Row = common.Row;
const Iterable = common.Iterable;
const Bool = boolean.Bool;
const NoneType = common.Opaque("struct B_NoneType");

const serial_id = registration.id("BITARRAY_ID");

// struct B_bitarray in bitarray.h. Bit i is bit i % 64 of word i / 64 of
// data. The bits of the last word past length are 0.
pub const Bitarray = extern struct {
    class: *Class,
    data: ?[*]u64,
    length: i64,
    // The number of true bits
    count: i64,

    pub const c_name = "struct B_bitarray";

    fn words(self: *Bitarray) []u64 {
        const n = wordCount(self.length);
        return if (n == 0) &.{} else self.data.?[0..n];
    }

    fn bit(self: *Bitarray, i: usize) bool {
        return (self.data.?[i >> 6] >> @intCast(i & 63)) & 1 != 0;
    }

    // Sets bit i to value and keeps count
    fn setBit(self: *Bitarray, i: usize, value: bool) void {
        const word = &self.data.?[i >> 6];
        const mask = @as(u64, 1) << @intCast(i & 63);
        const old = word.* & mask != 0;
        if (value) word.* |= mask else word.* &= ~mask;
        if (old != value) self.count += if (value) 1 else -1;
    }
};

// struct B_IteratorD_bitarray in bitarray.h
pub const Iterator = extern struct {
    class: *const IteratorClass,
    src: ?*Bitarray,
    next: i64,

    pub const c_name = "struct B_IteratorD_bitarray";
};

// struct B_IteratorD_bitarrayG_class in bitarray.h
const IteratorClass = extern struct {
    class: Class,
    __init__: *const fn (*Iterator, *Bitarray) callconv(.c) void,
    __serialize__: *const fn (*Iterator, *State) callconv(.c) void,
    __deserialize__: *const fn (?*Iterator, *State) callconv(.c) *Iterator,
    __next__: *const fn (*Iterator, *Word) callconv(.c) bool,

    pub const c_name = "struct B_IteratorD_bitarrayG_class";
    pub const c_fields = .{ .class = "" };
};

pub const c_values = .{
    .{ "ACTON_GC_KIND(struct B_bitarray, B_bitarrayG_GCFIELDS)", @backingInt(common.kindOf(Bitarray)) },
    .{ "ACTON_GC_KIND(struct B_IteratorD_bitarray, B_IteratorD_bitarrayG_GCFIELDS)", @backingInt(common.kindOf(Iterator)) },
};

// What this file uses of C
pub const c = struct {
    pub extern var B_bitarrayG_methods: Class;
    pub extern var B_IteratorG_methods: Class;
    pub extern var B_ValueErrorG_methods: Class;
    pub extern var B_MemoryErrorG_methods: Class;

    pub extern fn @"$add_header"(class_id: c_int, blob_size: i64, state: *State) *Row;
    pub extern fn B_listG_new(wit: ?*Iterable, iterable: Word) *common.List;
};

// The words of length bits
fn wordCount(length: i64) usize {
    return @intCast((@as(u64, @bitCast(length)) + 63) / 64);
}

// The bits of the last word of length bits that are in use
fn tailMask(length: i64) u64 {
    const used: u6 = @intCast(@as(u64, @bitCast(length)) & 63);
    return if (used == 0) std.math.maxInt(u64) else (@as(u64, 1) << used) - 1;
}

// Gives self length bits, all initial. The --db restore initializes a
// bitarray that an earlier pass allocated, so the store of data has the
// barrier.
fn initStorage(self: *Bitarray, length: i64, initial: bool) void {
    if (length < 0)
        common.raise(&c.B_ValueErrorG_methods, "bitarray length must be non-negative");
    const n = wordCount(length);
    if (n > std.math.maxInt(usize) / @sizeOf(u64))
        common.raise(&c.B_MemoryErrorG_methods, "bitarray is too large");

    self.length = length;
    self.count = if (initial) length else 0;
    if (n == 0) {
        self.data = null;
        return;
    }
    const data = common.pointerFree(u64, n);
    wbar.store(&self.data, data.ptr);
    @memset(data, if (initial) std.math.maxInt(u64) else 0);
    if (initial) data[n - 1] &= tailMask(length);
}

const index_text = common.staticStr("bitarray index out of range");

// B_bitarray_index_error, which the checked element access of bitarray.h
// raises
fn indexError(index: i64) callconv(.c) noreturn {
    @branchHint(.cold);
    exceptions.raiseIndexError(index, @constCast(&index_text));
}

// B_bitarray_checked_index in bitarray.h
inline fn checkedIndex(self: *Bitarray, index: i64) usize {
    if (index < 0 or index >= self.length) indexError(index);
    return @intCast(index);
}

fn new(length: i64, initial: bool) callconv(.c) *Bitarray {
    const self = common.cleared(Bitarray, comptime common.kindOf(Bitarray), &c.B_bitarrayG_methods);
    initStorage(self, length, initial);
    return self;
}

fn init(self: *Bitarray, length: i64, initial: bool) callconv(.c) ?*NoneType {
    initStorage(self, length, initial);
    return null;
}

fn isTrue(self: *Bitarray) callconv(.c) bool {
    return self.length != 0;
}

fn text(self: *Bitarray) callconv(.c) *Str {
    return class_hierarchy.text(self.class, self);
}

// Logical operations //////////////////////////////////////////////////////////

// A logical operation treats the missing end of the shorter operand as
// false. So an intersection has the shorter length and a union or a
// symmetric difference the longer.
const Op = enum { @"and", @"or", xor };

inline fn apply(comptime op: Op, a: u64, b: u64) u64 {
    return switch (op) {
        .@"and" => a & b,
        .@"or" => a | b,
        .xor => a ^ b,
    };
}

fn resultLength(comptime op: Op, left: i64, right: i64) i64 {
    return if (op == .@"and") @min(left, right) else @max(left, right);
}

fn wordAt(self: *Bitarray, i: usize) u64 {
    return if (i < wordCount(self.length)) self.data.?[i] else 0;
}

fn binary(comptime op: Op, left: *Bitarray, right: *Bitarray) *Bitarray {
    const length = resultLength(op, left.length, right.length);
    const result = new(length, false);
    const n = wordCount(length);
    for (0..n) |i| {
        var r = apply(op, wordAt(left, i), wordAt(right, i));
        if (i + 1 == n) r &= tailMask(length);
        result.data.?[i] = r;
        result.count += @popCount(r);
    }
    return result;
}

// Gives self a new length, in new memory. Bits past a smaller length are
// dropped and bits past the old length are false. The cost is proportional
// to the new length.
fn setLength(self: *Bitarray, length: i64) void {
    const shrinks = length < self.length;
    const old_words = wordCount(self.length);
    const new_words = wordCount(length);
    var data: ?[*]u64 = null;
    if (new_words > 0) {
        const kept = @min(old_words, new_words);
        const d = common.pointerFree(u64, new_words);
        if (kept > 0) @memcpy(d[0..kept], self.data.?[0..kept]);
        @memset(d[kept..], 0);
        d[new_words - 1] &= tailMask(length);
        data = d.ptr;
    }
    wbar.store(&self.data, data);
    self.length = length;
    if (shrinks) {
        self.count = 0;
        for (self.words()) |w| self.count += @popCount(w);
    }
}

// An in-place operation changes left and gives it the length that the
// binary operation gives its result. Its cost is proportional to the shorter
// of the two lengths, or to the length of right when left grows to it.
fn inPlace(comptime op: Op, left: *Bitarray, right: *Bitarray) *Bitarray {
    const length = resultLength(op, left.length, right.length);
    if (length != left.length) setLength(left, length);

    const n = wordCount(@min(left.length, right.length));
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

// Serialization ///////////////////////////////////////////////////////////////

// BITARRAY_ID is above ITEM_ID, so the generic serializer has written the
// header of the object and recorded self for back references already. The
// row holds the length and the words.
fn serializeBitarray(self: *Bitarray, state: *State) callconv(.c) void {
    const words = self.words();
    if (words.len > std.math.maxInt(c_int) - 1)
        common.raise(&c.B_ValueErrorG_methods, "bitarray is too large to serialize");
    const row = c.@"$add_header"(serial_id, @intCast(words.len + 1), state);
    const blob = row.blob();
    blob[0] = @ptrFromInt(@as(usize, @bitCast(self.length)));
    if (words.len > 0) @memcpy(@as([*]u64, @ptrCast(blob + 1))[0..words.len], words);
}

// The generic deserializer has read the header of the object. The object is
// registered under its row before the row of its words is read.
fn deserializeBitarray(restored: ?*Bitarray, state: *State) callconv(.c) *Bitarray {
    const self = if (restored) |r| r: {
        r.class = &c.B_bitarrayG_methods;
        break :r r;
    } else self: {
        const b = common.cleared(Bitarray, comptime common.kindOf(Bitarray), &c.B_bitarrayG_methods);
        serialize.register(b, state);
        break :self b;
    };

    const row = state.row orelse invalid();
    if (row.class_id != serial_id or row.blob_size < 1) invalid();
    state.row = row.next;
    state.row_no += 1;

    const length: i64 = @bitCast(@intFromPtr(row.blob()[0]));
    if (length < 0) invalid();
    const n = wordCount(length);
    if (n > std.math.maxInt(c_int) - 1 or row.blob_size != n + 1) invalid();

    initStorage(self, length, false);
    if (n > 0) {
        const data = self.data.?[0..n];
        @memcpy(data, @as([*]const u64, @ptrCast(row.blob() + 1))[0..n]);
        data[n - 1] &= tailMask(length);
        self.count = 0;
        for (data) |w| self.count += @popCount(w);
    }
    return self;
}

fn invalid() noreturn {
    common.raise(&c.B_ValueErrorG_methods, "invalid serialized bitarray");
}

// Iterators ///////////////////////////////////////////////////////////////////

// it.next, loaded on its own. A load of it as a pair with src, which LLVM
// would make, waits for the store of next by the call before, as a store
// does not forward to a wider load.
inline fn position(it: *Iterator) i64 {
    return @as(*const volatile i64, &it.next).*;
}

fn next(it: *Iterator, out: *Word) callconv(.c) bool {
    const n = position(it);
    const src = it.src.?;
    if (n >= src.length) return false;
    const i = checkedIndex(src, n);
    it.next = n + 1;
    out.* = boolean.box(src.bit(i));
    return true;
}

fn initIterator(it: *Iterator, src: *Bitarray) callconv(.c) void {
    it.src = src;
    it.next = 0;
}

fn newIterator(src: *Bitarray) callconv(.c) *Iterator {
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
    it.next = @as(*common.Int, @ptrCast(@alignCast(common.stepDeserialize(state).?))).val;
    return it;
}

var iterator_methods: IteratorClass = .{
    .class = .{ .name = "B_IteratorD_bitarray", .descriptor = common.descriptor(Iterator), .superclass = &c.B_IteratorG_methods },
    .__init__ = &initIterator,
    .__serialize__ = &serializeIterator,
    .__deserialize__ = &deserializeIterator,
    .__next__ = &next,
};

// Witnesses ///////////////////////////////////////////////////////////////////

// B_LogicalD_bitarray
const Logical = struct {
    const W = common.Opaque("struct B_LogicalD_bitarray");

    pub fn __and__(_: ?*W, left: *Bitarray, right: *Bitarray) callconv(.c) *Bitarray {
        return binary(.@"and", left, right);
    }

    pub fn __or__(_: ?*W, left: *Bitarray, right: *Bitarray) callconv(.c) *Bitarray {
        return binary(.@"or", left, right);
    }

    pub fn __xor__(_: ?*W, left: *Bitarray, right: *Bitarray) callconv(.c) *Bitarray {
        return binary(.xor, left, right);
    }

    pub fn __iand__(_: ?*W, left: *Bitarray, right: *Bitarray) callconv(.c) *Bitarray {
        return inPlace(.@"and", left, right);
    }

    pub fn __ior__(_: ?*W, left: *Bitarray, right: *Bitarray) callconv(.c) *Bitarray {
        return inPlace(.@"or", left, right);
    }

    pub fn __ixor__(_: ?*W, left: *Bitarray, right: *Bitarray) callconv(.c) *Bitarray {
        return inPlace(.xor, left, right);
    }
};

// B_MutIndexedD_bitarray, which keeps the boxed protocol ABI. Indexing a
// bitarray directly uses the raw functions of bitarray.h.
const MutIndexed = struct {
    const W = common.Opaque("struct B_MutIndexedD_bitarray");

    pub fn __getitem__(_: ?*W, self: *Bitarray, index: *common.Int) callconv(.c) *Bool {
        return boolean.box(self.bit(checkedIndex(self, index.val)));
    }

    pub fn __setitem__(_: ?*W, self: *Bitarray, index: *common.Int, value: *Bool) callconv(.c) ?*NoneType {
        self.setBit(checkedIndex(self, index.val), value.val);
        return null;
    }
};

// B_ContainerD_bitarray
const Container = struct {
    const W = common.Opaque("struct B_ContainerD_bitarray");

    pub fn __iter__(_: ?*W, self: *Bitarray) callconv(.c) *common.Iterator {
        return @ptrCast(newIterator(self));
    }

    pub fn __fromiter__(_: ?*W, iter_wit: ?*Iterable, iterable: Word) callconv(.c) *Bitarray {
        const values = c.B_listG_new(iter_wit, iterable);
        const result = new(values.length, false);
        for (0..@intCast(values.length)) |i| {
            if (@as(*Bool, @ptrCast(@alignCast(values.data.?[i]))).val) result.setBit(i, true);
        }
        return result;
    }

    pub fn __len__(_: ?*W, self: *Bitarray) callconv(.c) i64 {
        return self.length;
    }

    pub fn __contains__(_: ?*W, self: *Bitarray, value: *Bool) callconv(.c) bool {
        return if (value.val) self.count > 0 else self.count < self.length;
    }

    pub fn __containsnot__(wit: ?*W, self: *Bitarray, value: *Bool) callconv(.c) bool {
        return !__contains__(wit, self, value);
    }
};

// B_ShowD_bitarray
const Show = struct {
    const W = common.Opaque("struct B_ShowD_bitarray");

    pub fn __str__(_: ?*W, self: *Bitarray) callconv(.c) *Str {
        return text(self);
    }

    pub fn __repr__(_: ?*W, self: *Bitarray) callconv(.c) *Str {
        return text(self);
    }
};

// B_BoolD_bitarray
const BoolWitness = struct {
    const W = common.Opaque("struct B_BoolD_bitarray");

    pub fn __bool__(_: ?*W, self: *Bitarray) callconv(.c) bool {
        return isTrue(self);
    }
};

// What this file exports
pub const c_exports = .{
    .{ "B_bitarrayG_new", &new },
    .{ "B_bitarrayD___init__", &init },
    .{ "B_bitarrayD___serialize__", &serializeBitarray },
    .{ "B_bitarrayD___deserialize__", &deserializeBitarray },
    .{ "B_bitarray_index_error", &indexError },
    .{ "B_bitarray_bool", &isTrue },
    .{ "B_bitarray_str", &text },
    .{ "B_bitarray_repr", &text },
    .{ "B_IteratorD_bitarrayG_methods", &iterator_methods },
    .{ "B_IteratorD_bitarrayG_new", &newIterator },
    .{ "B_LogicalD_bitarrayD_", Logical },
    .{ "B_MutIndexedD_bitarrayD_", MutIndexed },
    .{ "B_ContainerD_bitarrayD_", Container },
    .{ "B_ShowD_bitarrayD_", Show },
    .{ "B_BoolD_bitarrayD_", BoolWitness },
};

comptime {
    common.exportAll(c_exports);
}
