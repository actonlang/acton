// The list: what generated code, the C runtime and the protocols call.
// timsort.zig has the sort of sorted().
//
// A method that calls into Acton, as for the __eq__ of an element, reads the
// length and the array of the list again after each call, which can change the
// list and free its array.

const std = @import("std");
const common = @import("common.zig");
const serialize = @import("serialize.zig");
const int = @import("int.zig");
const Float = @import("float.zig").Float;
// Only a fresh, statically typed literal can acquire a numeric tag.
// These bits lie above max_len. No extra field or change to the wire format.
// A machine with smaller pointer slots keeps ordinary boxed lists.
const numeric_storage = @sizeOf(Word) == 8;
const int_tag: i64 = 1 << 61;
const float_tag: i64 = 2 << 61;
const tag_mask: i64 = int_tag | float_tag;
comptime {
    if (numeric_storage and (@sizeOf(List) != 32 or List.max_len >= int_tag))
        @compileError("packed storage requires 64-bit slots and two spare capacity bits");
}
const registration = @import("registration.zig");
const wbar = @import("../rts/wbar.zig");

const Word = common.Word;
const Class = common.Class;
const Str = common.Str;
const Int = common.Int;
const Eq = common.Eq;
const Ord = common.Ord;
const Iterable = common.Iterable;
const Iterator = common.Iterator;
const NoneType = common.Opaque("struct B_NoneType");
const Show = common.Show;
const Slice = @import("slice.zig").Slice;
const State = common.State;

const class_id = registration.id("LIST_ID");

// struct B_list
pub const List = extern struct {
    class: *Class = &c.B_listG_methods,
    data: ?[*]Word = null,
    capacity: i64 = 0,
    length: i64 = 0,

    pub const c_name = "struct B_list";

    // The longest list, in elements. The data of a list then takes at most
    // maxInt(i64) bytes, so its size in bytes never overflows, and neither
    // does the sum of two lengths or a doubled capacity. It is far more than
    // any machine has memory for.
    pub const max_len = @min(std.math.maxInt(i64), std.math.maxInt(usize)) / @sizeOf(Word);

    inline fn tag(l: *const List) i64 {
        if (!numeric_storage) return 0;
        return l.capacity & tag_mask;
    }

    // A flat ilist shares data and length with List, but has a pointer
    // where the capacity would be. Its elements are always boxed.
    inline fn readTag(l: *const List) i64 {
        return if (l.class == &c.B_ilistG_methods) 0 else l.tag();
    }

    pub inline fn room(l: *const List) i64 {
        return l.capacity & ~tag_mask;
    }

    inline fn raw(l: *const List, comptime T: type) [*]T {
        return @ptrCast(@alignCast(l.data.?));
    }

    inline fn unboxed(comptime T: type, x: Word) T {
        const Box = if (T == i64) Int else Float;
        return @as(*const Box, @ptrCast(@alignCast(x.?))).val;
    }

    pub inline fn at(l: *const List, i: usize) Word {
        return switch (l.readTag()) {
            int_tag => int.boxed(l.raw(i64)[i]),
            float_tag => Float.box(l.raw(f64)[i]),
            else => l.data.?[i],
        };
    }

    pub inline fn number(l: *const List, comptime T: type, i: usize) T {
        if (l.tag() == (if (T == i64) int_tag else float_tag)) return l.raw(T)[i];
        return unboxed(T, l.data.?[i]);
    }

    pub inline fn checkedNumber(l: *const List, comptime T: type, n: i64) T {
        return l.number(T, l.position(n, &c.list_getitem_msg));
    }

    inline fn put(l: *List, i: usize, val: Word) void {
        switch (l.tag()) {
            int_tag => l.raw(i64)[i] = unboxed(i64, val),
            float_tag => l.raw(f64)[i] = unboxed(f64, val),
            else => wbar.store(&l.data.?[i], val),
        }
    }

    fn appendNumber(l: *List, comptime T: type, x: T) void {
        l.ensureAdditional(1);
        if (l.tag() == (if (T == i64) int_tag else float_tag)) {
            l.raw(T)[l.len()] = x;
        } else {
            wbar.store(&l.data.?[l.len()], if (T == i64) int.boxed(x) else Float.box(x));
        }
        l.length += 1;
    }

    fn packedBuffer(n: usize) ?[*]Word {
        const ptr = common.c.acton__allocator.malloc_atomic(n * @sizeOf(Word)) orelse return null;
        return @ptrCast(@alignCast(ptr));
    }

    // Only on a fresh literal. No transition on an already observable list.
    fn packFresh(l: *List, kind: i64) *List {
        if (!numeric_storage) return l;
        const n = l.len();
        if (n != 0) {
            const from = l.elements();
            const data = packedBuffer(n) orelse common.raiseNoMemory();
            for (from, 0..) |x, i| {
                if (kind == int_tag) {
                    @as([*]i64, @ptrCast(data))[i] = unboxed(i64, x);
                } else {
                    @as([*]f64, @ptrCast(data))[i] = unboxed(f64, x);
                }
            }
            wbar.store(&l.data, data);
        }
        l.capacity = kind | l.length;
        return l;
    }

    fn raiseTooLong() noreturn {
        common.raise(&c.B_ValueErrorG_methods, "result too long");
    }

    fn checkLen(n: i64) void {
        if (n < 0 or n > max_len) raiseTooLong();
    }

    pub fn new(wit: ?*Iterable, iterable: Word) *List {
        const l = List.sized(0);
        _ = l.__init__(wit, iterable);
        return l;
    }

    // An empty list with room for capacity elements
    pub fn sized(capacity: i64) *List {
        checkLen(capacity);
        const l = common.new(List{ .capacity = capacity });
        if (capacity > 0) l.data = common.elems(@intCast(capacity)).ptr;
        return l;
    }

    // A new list of n elements, null until the caller fills them, and the
    // elements. Stores through that second value need no write barrier, as a
    // local has held the array since it was allocated. Stores through the
    // list would: a collection can have marked the array in between
    // (rts/wbar.h).
    fn ofLen(n: i64) struct { *List, []Word } {
        const l = List.sized(0);
        if (n == 0) return .{ l, &.{} };
        const elems = common.elems(@intCast(n));
        l.data = elems.ptr;
        l.capacity = n;
        l.length = n;
        return .{ l, elems };
    }

    pub fn __init__(l: *List, iterable_wit: ?*Iterable, iterable: Word) callconv(.c) ?*NoneType {
        l.data = null;
        l.capacity = l.tag();
        l.length = 0;
        const wit = iterable_wit orelse return null;
        const x = iterable orelse return null;
        const it = wit.iter(x);
        while (it.next()) |elem| l.append(elem);
        return null;
    }

    pub fn __serialize__(l: *List, state: *State) callconv(.c) void {
        if (serialize.serializedBefore(l, class_id, state)) return;
        c.@"$val_serialize"(class_id, &l.length, state);
        for (0..l.len()) |i| common.stepSerialize(l.at(i), state);
    }

    pub fn __deserialize__(restored: ?*List, state: *State) callconv(.c) *List {
        const row = state.takeRow();
        if (serialize.restoredBefore(row, state)) |x| return @ptrCast(@alignCast(x));
        const n: i64 = @bitCast(@intFromPtr(row.blob()[0]));
        checkLen(n);
        const l = restored orelse List.sized(n);
        l.class = &c.B_listG_methods;
        serialize.register(l, state);
        l.length = n;
        l.capacity = n;
        // The --db restore fills a list that an earlier pass allocated
        if (n > 0 and l.data == null) wbar.store(&l.data, common.elems(@intCast(n)).ptr);
        for (0..@intCast(n)) |i| {
            const x = common.stepDeserialize(state);
            wbar.store(&l.data.?[i], x);
        }
        return l;
    }

    pub inline fn len(l: *const List) usize {
        return @intCast(l.length);
    }

    // Boxed view for native consumers. Only a boxed list returns a
    // writable view of its slots. An empty list can have null for data.
    pub fn elements(l: *const List) []Word {
        if (l.length == 0) return &.{};
        if (l.readTag() == 0) return l.data.?[0..l.len()];
        const xs = common.elems(l.len());
        for (xs, 0..) |*x, i| x.* = l.at(i);
        return xs;
    }

    // Memory for n more elements
    inline fn ensureAdditional(l: *List, n: i64) void {
        if (l.room() < l.length + n) l.grow(l.length + n);
    }

    // Explicit requests give the total capacity, including existing items.
    pub fn reserve(l: *List, n: i64) callconv(.c) ?*NoneType {
        if (n < 0) common.raise(&c.B_ValueErrorG_methods, "list.reserve requires a nonnegative element count");
        if (n > l.room()) {
            checkLen(n);
            l.resizeCapacity(n);
        }
        return null;
    }

    // Doubles the capacity until n elements fit
    noinline fn grow(l: *List, n: i64) void {
        checkLen(n);
        var capacity = @max(l.room(), 1);
        while (capacity < n) capacity <<= 1;
        // Doubling can pass the limit on lengths
        capacity = @min(capacity, max_len);
        l.resizeCapacity(capacity);
    }

    fn resizeCapacity(l: *List, capacity: i64) void {
        if (l.tag() != 0) {
            const data = packedBuffer(@intCast(capacity)) orelse common.raiseNoMemory();
            if (l.length != 0) @memcpy(data[0..l.len()], l.data.?[0..l.len()]);
            wbar.store(&l.data, data);
            l.capacity = l.tag() | capacity;
            return;
        }
        const size = @as(usize, @intCast(capacity)) * @sizeOf(Word);
        const allocator = &common.c.acton__allocator;
        const data = if (l.data) |old| allocator.realloc(@ptrCast(old), size) else allocator.malloc_cleared(size);
        wbar.store(&l.data, @ptrCast(@alignCast(data orelse common.raiseNoMemory())));
        l.capacity = capacity;
    }

    fn shrink(l: *List) void {
        if (l.room() <= 20 or 2 * l.length >= l.room()) return;
        if (l.length == 0) {
            _ = l.clear();
            return;
        }
        // Shrinking only saves memory, so a list keeps its larger array if the
        // smaller allocation fails
        if (l.tag() != 0) {
            const data = packedBuffer(l.len()) orelse return;
            @memcpy(data[0..l.len()], l.data.?[0..l.len()]);
            wbar.store(&l.data, data);
            l.capacity = l.tag() | l.length;
            return;
        }
        const memory = common.c.acton__allocator.malloc_cleared(l.len() * @sizeOf(Word)) orelse return;
        // The new array is filled while only a local holds it
        const data: [*]Word = @ptrCast(@alignCast(memory));
        @memcpy(data[0..l.len()], l.elements());
        wbar.store(&l.data, data);
        l.capacity = l.length;
    }

    // The n elements of the array from index i on, to be written, with the
    // write barrier for them. A move within the array needs it before the first
    // element moves, since a step of a sliced collection can scan the array
    // between two moves. The writes go through the result, not through l, so
    // that a local holds the array from the barrier on (rts/wbar.h).
    inline fn toWrite(l: *List, i: usize, n: usize) []Word {
        if (n == 0) return &.{};
        const elems = l.data.?[i..][0..n];
        if (l.tag() == 0) wbar.range(@ptrCast(elems.ptr), n * @sizeOf(Word));
        return elems;
    }

    // Moves the elements from index from on to index to
    fn move(l: *List, from: usize, to: usize) void {
        const n = l.len() - from;
        if (n == 0) return;
        @memmove(l.toWrite(to, n), l.data.?[from..][0..n]);
    }

    // The collector scans unused boxed slots too. Drop their references.
    fn truncate(l: *List, n: usize) void {
        if (n == 0) return;
        if (l.tag() == 0) @memset(l.data.?[l.len() - n ..][0..n], null);
        l.length -= @intCast(n);
    }

    pub fn append(l: *List, elem: Word) void {
        l.ensureAdditional(1);
        // Read length again. The comparison in ensureAdditional uses
        // one load of both capacity and length. The processor waits for the
        // store of length by the previous append before it can do that load,
        // and a loop of appends where the new length depends on it takes
        // almost twice as long.
        l.put(l.len(), elem);
        l.length += 1;
    }

    pub fn clear(l: *List) callconv(.c) ?*NoneType {
        l.data = null;
        l.capacity = l.tag();
        l.length = 0;
        return null;
    }

    pub fn copy(l: *List) callconv(.c) *List {
        const res = List.sized(0);
        res.capacity = l.tag();
        _ = res.reserve(l.length);
        _ = res.extend(l);
        return res;
    }

    pub fn extend(l: *List, other: *List) callconv(.c) ?*NoneType {
        const n = other.len();
        if (n == 0) return null;
        l.ensureAdditional(other.length);
        // other can be l, whose array ensureAdditional replaces
        if (l.tag() == other.tag()) {
            @memcpy(l.toWrite(l.len(), n), other.data.?[0..n]);
        } else {
            for (0..n) |i| l.put(l.len() + i, other.at(i));
        }
        l.length += @intCast(n);
        return null;
    }

    pub fn pop(l: *List, n: ?*Int) callconv(.c) Word {
        const i = l.position(if (n) |x| x.val else -1, &pop_message);
        const elem = l.at(i);
        l.remove(i);
        return elem;
    }

    // Takes the element at index i out
    fn remove(l: *List, i: usize) void {
        l.move(i + 1, i);
        l.truncate(1);
        l.shrink();
    }

    // start and stop work as in slice notation: a negative position counts
    // from the end of the list, and a position past either end is cut to the
    // list.
    pub fn index(l: *List, eq_wit: *Eq, show: *Show, val: Word, start: i64, stop: ?*Int) callconv(.c) i64 {
        const from = if (start < 0) start + l.length else start;
        const to = if (stop) |x| (if (x.val < 0) x.val + l.length else x.val) else l.length;
        var i = @max(from, 0);
        while (i < @min(to, l.length)) : (i += 1)
            if (eq_wit.eq(val, l.at(@intCast(i)))) return i;
        c.B_KeyError_raise(show, val, @constCast(&index_message));
    }

    pub fn count(l: *List, wit: *Eq, val: Word) callconv(.c) i64 {
        var n: i64 = 0;
        var i: usize = 0;
        while (i < l.len()) : (i += 1) n += @intFromBool(wit.eq(val, l.at(i)));
        return n;
    }

    // What generated code calls for a list without a witness

    fn @"bool"(l: *List) callconv(.c) bool {
        return l.length > 0;
    }

    // The index that n stands for, which counts from the end if n is
    // negative. No element there raises an IndexError with message.
    inline fn position(l: *const List, n: i64, message: *const Str) usize {
        const i = if (n < 0) l.length + n else n;
        if (i < 0 or i >= l.length) c.B_IndexError_raise(i, @constCast(message));
        return @intCast(i);
    }

    // Inline, so that a loop over range(len(xs)) that reads xs[i] can do
    // without the check when the length is stable
    pub inline fn getitem(l: *const List, n: i64) Word {
        // Before the array, which is null for an empty list
        const i = l.position(n, &c.list_getitem_msg);
        return l.at(i);
    }

    fn setitem(l: *List, n: i64, val: Word) callconv(.c) ?*NoneType {
        const i = l.position(n, &setitem_message);
        l.put(i, val);
        return null;
    }

    fn delitem(l: *List, n: i64) callconv(.c) ?*NoneType {
        const i = if (n < 0) l.length + n else n;
        if (i >= 0 and i < l.length) l.remove(@intCast(i));
        return null;
    }

    fn getslice(l: *List, slc: *Slice) *List {
        const part = slc.of(l.length);
        const res, const to = List.ofLen(part.len);
        if (part.step == 1 and l.tag() == 0) {
            @memcpy(to, l.elements()[part.at(0)..][0..to.len]);
        } else {
            // Box only the selected items, even for a slice of a large list.
            for (to, 0..) |*x, i| x.* = l.at(part.at(i));
        }
        return res;
    }

    fn setslice(l: *List, wit: ?*Iterable, slc: *Slice, iterable: Word) callconv(.c) ?*NoneType {
        const new_elems = List.new(wit, iterable).elements();
        const part = slc.of(l.length);
        const old_len: usize = @intCast(part.len);
        if (part.step != 1) {
            if (new_elems.len != old_len) common.raise(&c.B_ValueErrorG_methods, "setslice: illegal slice");
            for (new_elems, 0..) |x, i| l.put(part.at(i), x);
            return null;
        }
        const from = part.at(0);
        if (new_elems.len > old_len) {
            const more = new_elems.len - old_len;
            l.ensureAdditional(@intCast(more));
            l.move(from + old_len, from + new_elems.len);
            l.length += @intCast(more);
        } else if (new_elems.len < old_len) {
            l.move(from + old_len, from + new_elems.len);
            l.truncate(old_len - new_elems.len);
        }
        if (l.tag() == 0) {
            @memcpy(l.toWrite(from, new_elems.len), new_elems);
        } else for (new_elems, 0..) |x, i| l.put(from + i, x);
        return null;
    }

    fn delslice(l: *List, slc: *Slice) callconv(.c) ?*NoneType {
        const part = slc.of(l.length);
        if (part.len == 0) return null;
        const deleted: usize = @intCast(part.len);
        // With a backward step the last element of the slice is the first in
        // the list
        const from = part.at(if (part.step < 0) deleted - 1 else 0);
        const gap = @abs(part.step) - 1;
        // The elements between two deleted ones move down as one block
        const data = l.toWrite(from, l.len() - from);
        for (0..deleted - 1) |i|
            @memmove(data[i * gap ..][0..gap], data[i * (gap + 1) + 1 ..][0..gap]);
        const last = (deleted - 1) * (gap + 1) + 1;
        const rest = l.len() - from - last;
        @memmove(data[last - deleted ..][0..rest], data[last..][0..rest]);
        l.truncate(deleted);
        return null;
    }

    fn iter(l: *List) callconv(.c) *Iterator {
        return @ptrCast(IteratorD_list.new(l));
    }

    // The iterator owns a copy, so a later change of l does not show in it
    fn reversed(l: *List) *Iterator {
        const res, const to = List.ofLen(l.length);
        for (to, 1..) |*x, i| x.* = l.at(to.len - i);
        return res.iter();
    }

    fn add(a: *List, b: *List) *List {
        const n = a.length + b.length;
        checkLen(n);
        const res = List.sized(0);
        res.capacity = a.tag();
        _ = res.reserve(n);
        _ = res.extend(a);
        _ = res.extend(b);
        return res;
    }

    // The length of n copies of l. n times the length could overflow, so n is
    // checked against how many copies fit.
    fn repeatedLen(l: *const List, n: i64) i64 {
        if (n > @divTrunc(max_len, l.length)) raiseTooLong();
        return l.length * n;
    }

    fn mul(l: *List, n: i64) *List {
        if (l.length == 0 or n <= 0) return List.sized(0);
        const res = List.sized(0);
        res.capacity = l.tag();
        _ = res.reserve(l.repeatedLen(n));
        _ = res.extend(l);
        res.imul(n);
        return res;
    }

    // Fills xs with copies of its first n elements, twice as many each time
    fn repeat(xs: []Word, n: usize) void {
        var done = n;
        while (done < xs.len) {
            const more = @min(done, xs.len - done);
            @memcpy(xs[done..][0..more], xs[0..more]);
            done += more;
        }
    }

    // Repeats the elements of l n times in l, or removes them if n <= 0. Only
    // the added copies are written.
    fn imul(l: *List, n: i64) callconv(.c) void {
        if (n <= 0) {
            _ = l.clear();
            return;
        }
        if (l.length == 0 or n == 1) return;
        const total: usize = @intCast(l.repeatedLen(n));
        const old = l.len();
        l.ensureAdditional(@intCast(total - old));
        const xs = l.data.?[0..total];
        if (l.tag() == 0) wbar.range(@ptrCast(xs[old..].ptr), (total - old) * @sizeOf(Word));
        repeat(xs, old);
        l.length = @intCast(total);
    }

    fn insert(l: *List, n: i64, elem: Word) callconv(.c) ?*NoneType {
        const i: usize = @intCast(if (n < 0) @max(l.length + n, 0) else @min(n, l.length));
        l.ensureAdditional(1);
        l.move(i, i + 1);
        l.length += 1;
        l.put(i, elem);
        return null;
    }

    fn reverse(l: *List) callconv(.c) ?*NoneType {
        std.mem.reverse(Word, l.toWrite(0, l.len()));
        return null;
    }

    pub fn text(l: *List, show: *Show) *Str {
        const parts = List.sized(l.length);
        var i: usize = 0;
        while (i < l.len()) : (i += 1) parts.append(show.repr(l.at(i)));
        return c.B_strD_join_par('[', parts, ']');
    }

    fn contains(l: *List, wit: *Eq, x: Word) bool {
        var i: usize = 0;
        while (i < l.len()) : (i += 1) if (wit.eq(x, l.at(i))) return true;
        return false;
    }

    fn eq(a: *List, b: *List, wit: *Eq) bool {
        if (a == b) return true;
        if (a.length != b.length) return false;
        var i: usize = 0;
        while (i < a.len()) : (i += 1) if (wit.ne(a.at(i), b.at(i))) return false;
        return true;
    }

    fn lt(a: *List, b: *List, wit: *Ord) bool {
        var i: usize = 0;
        while (i < @min(a.len(), b.len())) : (i += 1)
            if (!wit.eq(a.at(i), b.at(i))) return wit.lt(a.at(i), b.at(i));
        return a.length < b.length;
    }
};

// Constant messages, so that a raise allocates none
const pop_message = common.staticStr("pop: index outside list");
const index_message = common.staticStr("element is not in list");
const getitem_message = common.staticStr("getitem: index outside list");
const setitem_message = common.staticStr("setitem: index outside list");

// What C and generated code call by another signature. An operation that makes
// a list gets the class of the result as its last argument, which is always
// that of list.
const Entry = struct {
    fn packInt(l: *List) callconv(.c) *List {
        return l.packFresh(int_tag);
    }
    fn packFloat(l: *List) callconv(.c) *List {
        return l.packFresh(float_tag);
    }
    fn appendInt(l: *List, x: i64) callconv(.c) ?*NoneType {
        l.appendNumber(i64, x);
        return null;
    }
    fn appendFloat(l: *List, x: f64) callconv(.c) ?*NoneType {
        l.appendNumber(f64, x);
        return null;
    }
    fn new(wit: ?*Iterable, iterable: Word) callconv(.c) *List {
        return List.new(wit, iterable);
    }

    fn sized(capacity: i64) callconv(.c) *List {
        return List.sized(capacity);
    }

    fn append(l: *List, elem: Word) callconv(.c) ?*NoneType {
        l.append(elem);
        return null;
    }

    fn sizedOf(capacity: i64, _: *Class) callconv(.c) *List {
        return List.sized(capacity);
    }

    fn getslice(l: *List, slc: *Slice, _: *Class) callconv(.c) *List {
        return l.getslice(slc);
    }

    fn reversed(l: *List, _: *Class) callconv(.c) *Iterator {
        return l.reversed();
    }

    fn add(a: *List, b: *List, _: *Class) callconv(.c) *List {
        return a.add(b);
    }

    fn mul(l: *List, n: i64, _: *Class) callconv(.c) *List {
        return l.mul(n);
    }
};

// struct B_IteratorD_list
pub const IteratorD_list = extern struct {
    class: *const Methods = &methods,
    src: Word,
    // src as a list
    data: ?*List,
    nxt: i64 = 0,

    pub const c_name = "struct B_IteratorD_list";

    const Methods = common.IteratorClass(IteratorD_list, List);

    fn new(l: *List) *IteratorD_list {
        return common.new(IteratorD_list{ .src = l, .data = l });
    }

    fn __init__(it: *IteratorD_list, l: *List) callconv(.c) void {
        it.src = l;
        it.data = l;
        it.nxt = 0;
    }

    // Reads the length and the array on every step: the body of the loop can
    // change the list, also through another reference
    fn __next__(it: *IteratorD_list, out: *Word) callconv(.c) bool {
        const l = it.data.?;
        if (it.nxt >= l.length) return false;
        out.* = l.at(@intCast(it.nxt));
        it.nxt += 1;
        return true;
    }

    fn __serialize__(it: *IteratorD_list, state: *State) callconv(.c) void {
        common.stepSerialize(it.src, state);
        common.stepSerialize(int.boxed(it.nxt), state);
    }

    fn __deserialize__(restored: ?*IteratorD_list, state: *State) callconv(.c) *IteratorD_list {
        const it = restored orelse it: {
            const it = common.cleared(IteratorD_list, common.kindOf(IteratorD_list), &methods);
            serialize.register(it, state);
            break :it it;
        };
        wbar.store(&it.src, common.stepDeserialize(state));
        wbar.store(&it.data, sourceOf(it.src));
        it.nxt = serialize.unboxed(state).val;
        return it;
    }

    // src as a list. A list that is frozen while an iterator reads it is
    // restored as an ilist whose elements lie in one array, which a list can
    // read.
    fn sourceOf(src: Word) ?*List {
        const l: *List = @ptrCast(@alignCast(src orelse return null));
        if (l.class != &c.B_listG_methods and l.class != &c.B_ilistG_methods)
            common.raise(&c.B_ValueErrorG_methods, "list iterator source is not a list");
        return l;
    }

    var methods: Methods = .{
        .class = .{ .name = "B_IteratorD_list", .descriptor = common.descriptor(IteratorD_list), .superclass = &c.B_IteratorG_methods },
        .__init__ = &__init__,
        .__serialize__ = &__serialize__,
        .__deserialize__ = &__deserialize__,
        .__next__ = &__next__,
    };
};

const SequenceD_list = opaque {
    pub const c_name = "struct B_SequenceD_list";

    pub fn __getitem__(_: ?*SequenceD_list, l: *List, n: *Int) callconv(.c) Word {
        return l.getitem(n.val);
    }

    pub fn __getslice__(_: ?*SequenceD_list, l: *List, slc: *Slice) callconv(.c) *List {
        return l.getslice(slc);
    }

    pub fn __reversed__(_: ?*SequenceD_list, l: *List) callconv(.c) *Iterator {
        return l.reversed();
    }

    pub fn insert(_: ?*SequenceD_list, l: *List, n: i64, elem: Word) callconv(.c) ?*NoneType {
        return l.insert(n, elem);
    }

    pub fn append(_: ?*SequenceD_list, l: *List, elem: Word) callconv(.c) ?*NoneType {
        l.append(elem);
        return null;
    }

    pub fn reverse(_: ?*SequenceD_list, l: *List) callconv(.c) ?*NoneType {
        return l.reverse();
    }
};

const SliceableD_SequenceD_list = opaque {
    pub const c_name = "struct B_SliceableD_SequenceD_list";

    pub fn __getitem__(_: ?*SliceableD_SequenceD_list, l: *List, n: *Int) callconv(.c) Word {
        return l.getitem(n.val);
    }

    pub fn __getslice__(_: ?*SliceableD_SequenceD_list, l: *List, slc: *Slice) callconv(.c) *List {
        return l.getslice(slc);
    }

    pub fn __setslice__(_: ?*SliceableD_SequenceD_list, l: *List, wit: ?*Iterable, slc: *Slice, iterable: Word) callconv(.c) ?*NoneType {
        return l.setslice(wit, slc, iterable);
    }

    pub fn __delslice__(_: ?*SliceableD_SequenceD_list, l: *List, slc: *Slice) callconv(.c) ?*NoneType {
        return l.delslice(slc);
    }
};

const IndexedD_SliceableD_SequenceD_list = opaque {
    pub const c_name = "struct B_IndexedD_SliceableD_SequenceD_list";

    pub fn __getitem__(_: ?*IndexedD_SliceableD_SequenceD_list, l: *List, n: *Int) callconv(.c) Word {
        return l.getitem(n.val);
    }

    pub fn __setitem__(_: ?*IndexedD_SliceableD_SequenceD_list, l: *List, n: *Int, val: Word) callconv(.c) ?*NoneType {
        return l.setitem(n.val, val);
    }

    pub fn __delitem__(_: ?*IndexedD_SliceableD_SequenceD_list, l: *List, n: *Int) callconv(.c) ?*NoneType {
        return l.delitem(n.val);
    }
};

const CollectionD_SequenceD_list = opaque {
    pub const c_name = "struct B_CollectionD_SequenceD_list";

    pub fn __iter__(_: ?*CollectionD_SequenceD_list, l: *List) callconv(.c) *Iterator {
        return l.iter();
    }

    pub fn __fromiter__(_: ?*CollectionD_SequenceD_list, wit: ?*Iterable, iterable: Word) callconv(.c) *List {
        return List.new(wit, iterable);
    }

    pub fn __len__(_: ?*CollectionD_SequenceD_list, l: *List) callconv(.c) i64 {
        return l.length;
    }
};

const TimesD_SequenceD_list = opaque {
    pub const c_name = "struct B_TimesD_SequenceD_list";

    pub fn __add__(_: ?*TimesD_SequenceD_list, a: *List, b: *List) callconv(.c) *List {
        return a.add(b);
    }

    pub fn __zero__(_: ?*TimesD_SequenceD_list) callconv(.c) *List {
        return List.sized(0);
    }

    pub fn __mul__(_: ?*TimesD_SequenceD_list, l: *List, n: *Int) callconv(.c) *List {
        return l.mul(n.val);
    }

    pub fn __iadd__(_: ?*TimesD_SequenceD_list, a: *List, b: *List) callconv(.c) *List {
        _ = a.extend(b);
        return a;
    }

    pub fn __imul__(_: ?*TimesD_SequenceD_list, l: *List, n: *Int) callconv(.c) *List {
        l.imul(n.val);
        return l;
    }
};

// struct B_ContainerD_list
const ContainerD_list = extern struct {
    class: *Class,
    parents: [3]*anyopaque,
    elem: *Eq,

    pub const c_name = "struct B_ContainerD_list";
    pub const c_fields = .{ .parents = [_][]const u8{ "W_EqD_AD_Container", "", "" }, .elem = "W_EqD_AD_ContainerD_list" };

    pub fn __contains__(wit: *ContainerD_list, l: *List, x: Word) callconv(.c) bool {
        return l.contains(wit.elem, x);
    }

    pub fn __containsnot__(wit: *ContainerD_list, l: *List, x: Word) callconv(.c) bool {
        return !l.contains(wit.elem, x);
    }
};

// struct B_EqD_list
const EqD_list = extern struct {
    class: *Class,
    elem: *Eq,

    pub const c_name = "struct B_EqD_list";
    pub const c_fields = .{ .elem = "W_EqD_AD_EqD_list" };

    pub fn __eq__(wit: *EqD_list, a: *List, b: *List) callconv(.c) bool {
        return a.eq(b, wit.elem);
    }
};

// struct B_OrdD_list
const OrdD_list = extern struct {
    class: *Class,
    elem: *Ord,

    pub const c_name = "struct B_OrdD_list";
    pub const c_fields = .{ .elem = "W_OrdD_AD_OrdD_list" };

    pub fn __lt__(wit: *OrdD_list, a: *List, b: *List) callconv(.c) bool {
        return a.lt(b, wit.elem);
    }
};

const BoolD_list = opaque {
    pub const c_name = "struct B_BoolD_list";

    pub fn __bool__(_: ?*BoolD_list, l: *List) callconv(.c) bool {
        return l.bool();
    }
};

// struct B_ShowD_list
const ShowD_list = extern struct {
    class: *Class,
    elem: *Show,

    pub const c_name = "struct B_ShowD_list";
    pub const c_fields = .{ .elem = "W_ShowD_AD_ShowD_list" };

    pub fn __str__(wit: *ShowD_list, l: *List) callconv(.c) *Str {
        return l.text(wit.elem);
    }

    pub fn __repr__(wit: *ShowD_list, l: *List) callconv(.c) *Str {
        return l.text(wit.elem);
    }
};

// What this file uses of C
pub const c = struct {
    pub extern var B_listG_methods: Class;
    pub extern var B_ilistG_methods: Class;
    pub extern var B_IteratorG_methods: Class;
    pub extern var B_ValueErrorG_methods: Class;
    pub extern const list_getitem_msg: Str;

    pub extern fn B_IndexError_raise(index: i64, message: ?*Str) noreturn;
    pub extern fn B_KeyError_raise(show_key: *Show, key: Word, message: ?*Str) noreturn;
    pub extern fn B_strD_join_par(left: c_char, elems: *List, right: c_char) *Str;
    pub extern fn @"$val_serialize"(id: c_int, val: *anyopaque, state: *State) void;
};

// What this file exports
pub const c_exports = .{
    .{ "B_list_pack_int", &Entry.packInt },
    .{ "B_list_pack_float", &Entry.packFloat },
    .{ "B_list_append_int", &Entry.appendInt },
    .{ "B_list_append_float", &Entry.appendFloat },
    .{ "B_listG_new", &Entry.new },
    .{ "B_listD_new", &Entry.sized },
    .{ "B_listD_", List },
    .{ "B_list_bool", &List.bool },
    .{ "B_list_base_append", &Entry.append },
    .{ "B_listD_extend", &List.extend },
    .{ "B_list_base_extend", &List.extend },
    .{ "B_list_base_setitem", &List.setitem },
    .{ "B_list_base_delitem", &List.delitem },
    .{ "B_list_base_setslice", &List.setslice },
    .{ "B_list_base_delslice", &List.delslice },
    .{ "B_list_base_iter", &List.iter },
    .{ "B_list_base_imul", &List.imul },
    .{ "B_list_base_insert", &List.insert },
    .{ "B_list_base_reverse", &List.reverse },
    .{ "B_list_base_new", &Entry.sizedOf },
    .{ "B_list_base_getslice", &Entry.getslice },
    .{ "B_list_base_reversed", &Entry.reversed },
    .{ "B_list_base_add", &Entry.add },
    .{ "B_list_base_mul", &Entry.mul },
    .{ "list_getitem_msg", &getitem_message },
    .{ "B_IteratorD_listG_methods", &IteratorD_list.methods },
    .{ "B_SequenceD_listD_", SequenceD_list },
    .{ "B_SliceableD_SequenceD_listD_", SliceableD_SequenceD_list },
    .{ "B_IndexedD_SliceableD_SequenceD_listD_", IndexedD_SliceableD_SequenceD_list },
    .{ "B_CollectionD_SequenceD_listD_", CollectionD_SequenceD_list },
    .{ "B_TimesD_SequenceD_listD_", TimesD_SequenceD_list },
    .{ "B_ContainerD_listD_", ContainerD_list },
    .{ "B_EqD_listD_", EqD_list },
    .{ "B_OrdD_listD_", OrdD_list },
    .{ "B_BoolD_listD_", BoolD_list },
    .{ "B_ShowD_listD_", ShowD_list },
};

comptime {
    common.exportAll(@This());
}
