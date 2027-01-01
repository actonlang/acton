// The builtin array: an unboxed array of ints or floats of fixed length, its
// constructor and __init__, serialization, str, truth, its iterator and the
// methods of its witnesses.
//
// array.h is what C sees of it: the structs and what generated C inlines,
// the checked element access, the length and the iteration of a for loop,
// and the declarations of what this file exports. ../c_checks.zig checks
// them against the Zig code. The witness methods here do what the inline
// functions of array.h do: keep the two in step.
//
// A raise longjmps out of the Zig frames that called it. Zig knows nothing of
// that, so no defer or errdefer may wait in a function that can raise.

const std = @import("std");
const common = @import("common.zig");
const registration = @import("registration.zig");
const serialize = @import("serialize.zig");
const IndexError = @import("exceptions.zig").IndexError;
const int = @import("int.zig");
const Float = @import("float.zig").Float;
const wbar = @import("../rts/wbar.zig");

const Word = common.Word;
const Class = common.Class;
const Str = common.Str;
const State = common.State;
const Row = common.Row;
const Show = common.Show;
const Eq = common.Eq;
const Iterable = common.Iterable;
const NoneType = common.Opaque("struct B_NoneType");

const serial_id = registration.id("ARRAY_ID");

pub const c_values = .{
    .{ "B_ARRAY_INT", @backingInt(ElementKind.int) },
    .{ "B_ARRAY_FLOAT", @backingInt(ElementKind.float) },
    .{ "ACTON_GC_KIND(struct B_array, B_arrayG_GCFIELDS)", @backingInt(common.kindOf(Array)) },
    .{ "ACTON_GC_KIND(struct B_IteratorD_array, B_IteratorD_arrayG_GCFIELDS)", @backingInt(common.kindOf(IteratorD_array)) },
};

// enum B_array_kind in array.h: the type of the elements
pub const ElementKind = enum(c_uint) { int = 0, float = 1 };

// struct B_array in array.h. data holds length words, ints or floats.
pub const Array = extern struct {
    class: *Class,
    data: ?[*]u64,
    kind: ElementKind,
    length: i64,

    pub const c_name = "struct B_array";

    fn ints(self: *Array) [*]i64 {
        return @ptrCast(self.data.?);
    }

    fn floats(self: *Array) [*]f64 {
        return @ptrCast(self.data.?);
    }

    fn new(wit: *Element, length: i64, initial: Word) callconv(.c) *Array {
        const self = common.cleared(Array, comptime common.kindOf(Array), &c.B_arrayG_methods);
        self.initStorage(kindFor(wit), length, initial);
        return self;
    }

    pub fn __init__(self: *Array, wit: *Element, length: i64, initial: Word) callconv(.c) ?*NoneType {
        self.initStorage(kindFor(wit), length, initial);
        return null;
    }

    // Gives self length elements of kind, all initial or 0 if initial is None.
    // The --db restore initializes an array that an earlier pass allocated, so
    // the store of data has the barrier.
    fn initStorage(self: *Array, kind: ElementKind, length: i64, initial: Word) void {
        if (length < 0)
            common.raise(&c.B_ValueErrorG_methods, "array length must be non-negative");
        if (@as(u64, @intCast(length)) > max_words)
            common.raise(&c.B_MemoryErrorG_methods, "array is too large");

        self.kind = kind;
        self.length = length;
        if (length == 0) {
            self.data = null;
            return;
        }
        const data = common.pointerFree(u64, @intCast(length));
        wbar.store(&self.data, data.ptr);
        if (initial == null) {
            @memset(data, 0);
        } else switch (kind) {
            .int => @memset(data, @bitCast(intOf(initial))),
            .float => @memset(data, @bitCast(floatOf(initial))),
        }
    }

    // The element at index, boxed
    pub fn __getitem__(self: *Array, index: i64) callconv(.c) Word {
        const i = self.checkedIndex(index);
        return switch (self.kind) {
            .int => int.boxed(self.ints()[i]),
            .float => Float.box(self.floats()[i]),
        };
    }

    // Stores value, a box of the element type, at index
    pub fn __setitem__(self: *Array, index: i64, value: Word) callconv(.c) ?*NoneType {
        const i = self.checkedIndex(index);
        switch (self.kind) {
            .int => {
                const x = intOf(value);
                self.ints()[i] = x;
            },
            .float => {
                const x = floatOf(value);
                self.floats()[i] = x;
            },
        }
        return null;
    }

    // B_array_checked_index in array.h
    inline fn checkedIndex(self: *Array, index: i64) usize {
        if (index < 0 or index >= self.length) indexError(index);
        return @intCast(index);
    }

    // B_array_index_error, which the checked element access of array.h raises
    fn indexError(index: i64) callconv(.c) noreturn {
        @branchHint(.cold);
        IndexError.raise(index, @constCast(&index_text));
    }

    const index_text = common.staticStr("array index out of range");

    fn @"bool"(self: *Array) callconv(.c) bool {
        return self.length != 0;
    }

    // The elements in [| and |], each by show, or as %lld or %g if show is null
    // or the Show of int or float
    fn text(self: *Array, show: ?*Show) callconv(.c) *Str {
        const parts = common.List.sized(self.length);
        const native = switch (self.kind) {
            .int => &c.B_ShowD_intG_methods,
            .float => &c.B_ShowD_floatG_methods,
        };
        const by_format = if (show) |s| @as(*const anyopaque, s.class) == @as(*const anyopaque, native) else true;
        var i: usize = 0;
        while (i < self.length) : (i += 1) {
            const part = switch (self.kind) {
                .int => if (by_format)
                    common.c.@"$FORMAT"("%lld", @as(c_longlong, self.ints()[i]))
                else
                    show.?.repr(int.boxed(self.ints()[i])),
                .float => if (by_format)
                    common.c.@"$FORMAT"("%g", self.floats()[i])
                else
                    show.?.repr(Float.box(self.floats()[i])),
            };
            parts.append(part);
        }
        const joined = c.B_strD_join_par('[', parts, ']');
        const bracketed = if (joined.bytes != null) joined else c.actStrFlatten(joined);
        return common.c.@"$FORMAT"("[|%.*s|]", @as(c_int, @intCast(bracketed.nbytes - 2)), bracketed.bytes.? + 1);
    }

    // ARRAY_ID is above ITEM_ID, so the generic serializer has written the
    // header of the object and recorded self for back references already. The
    // row holds the kind, the length and the elements.
    pub fn __serialize__(self: *Array, state: *State) callconv(.c) void {
        if (self.length > std.math.maxInt(c_int) - 2)
            common.raise(&c.B_ValueErrorG_methods, "array is too large to serialize");
        const row = c.@"$add_header"(serial_id, self.length + 2, state);
        const blob = row.blob();
        blob[0] = @ptrFromInt(@backingInt(self.kind));
        blob[1] = @ptrFromInt(@as(usize, @intCast(self.length)));
        const n: usize = @intCast(self.length);
        if (n > 0) @memcpy(@as([*]u64, @ptrCast(blob + 2))[0..n], self.data.?[0..n]);
    }

    // The generic deserializer has read the header of the object. The object is
    // registered under its row before the row of its elements is read.
    pub fn __deserialize__(restored: ?*Array, state: *State) callconv(.c) *Array {
        const self = if (restored) |r| r: {
            r.class = &c.B_arrayG_methods;
            break :r r;
        } else self: {
            const a = common.cleared(Array, comptime common.kindOf(Array), &c.B_arrayG_methods);
            serialize.register(a, state);
            break :self a;
        };

        const row = state.row orelse invalid();
        if (row.class_id != serial_id or row.blob_size < 2) invalid();
        state.row = row.next;
        state.row_no += 1;

        const kind = @intFromPtr(row.blob()[0]);
        const length: i64 = @bitCast(@intFromPtr(row.blob()[1]));
        if (kind > @backingInt(ElementKind.float) or length < 0 or
            length > std.math.maxInt(c_int) - 2 or row.blob_size != length + 2)
            invalid();

        self.initStorage(@fromBackingInt(@intCast(kind)), length, null);
        const n: usize = @intCast(length);
        if (n > 0) @memcpy(self.data.?[0..n], @as([*]const u64, @ptrCast(row.blob() + 2))[0..n]);
        return self;
    }

    fn invalid() noreturn {
        common.raise(&c.B_ValueErrorG_methods, "invalid serialized array");
    }
};

// struct B_IteratorD_array in array.h
pub const IteratorD_array = extern struct {
    class: *const IteratorClass,
    src: ?*Array,
    next: i64,

    pub const c_name = "struct B_IteratorD_array";

    fn new(src: *Array) callconv(.c) *IteratorD_array {
        const it = common.cleared(IteratorD_array, comptime common.kindOf(IteratorD_array), &methods);
        it.__init__(src);
        return it;
    }

    fn __init__(it: *IteratorD_array, src: *Array) callconv(.c) void {
        it.src = src;
        it.next = 0;
    }

    // Boxes the element. $arrayD_U__next_int and
    // $arrayD_U__next_float in array.h are the raw ones of generated loops.
    fn __next__(it: *IteratorD_array, out: *Word) callconv(.c) bool {
        const n = it.position();
        const src = it.src.?;
        if (n >= src.length) return false;
        const i: usize = @intCast(n);
        it.next = n + 1;
        out.* = switch (src.kind) {
            .int => int.boxed(src.ints()[i]),
            .float => Float.box(src.floats()[i]),
        };
        return true;
    }

    // it.next, loaded on its own. A load of it as a pair with src, which LLVM
    // would make, waits for the store of next by the call before, as a store
    // does not forward to a wider load.
    inline fn position(it: *IteratorD_array) i64 {
        return @as(*const volatile i64, &it.next).*;
    }

    fn __serialize__(it: *IteratorD_array, state: *State) callconv(.c) void {
        common.stepSerialize(it.src, state);
        common.stepSerialize(int.boxed(it.next), state);
    }

    fn __deserialize__(restored: ?*IteratorD_array, state: *State) callconv(.c) *IteratorD_array {
        const it = restored orelse it: {
            const it = common.cleared(IteratorD_array, comptime common.kindOf(IteratorD_array), &methods);
            serialize.register(it, state);
            break :it it;
        };
        wbar.store(&it.src, @ptrCast(@alignCast(common.stepDeserialize(state))));
        it.next = intOf(common.stepDeserialize(state));
        return it;
    }

    var methods: IteratorClass = .{
        .class = .{ .name = "B_IteratorD_array", .descriptor = common.descriptor(IteratorD_array), .superclass = &c.B_IteratorG_methods },
        .__init__ = &__init__,
        .__serialize__ = &__serialize__,
        .__deserialize__ = &__deserialize__,
        .__next__ = &__next__,
    };
};

// struct B_IteratorD_arrayG_class in array.h
const IteratorClass = extern struct {
    class: Class,
    __init__: *const fn (*IteratorD_array, *Array) callconv(.c) void,
    __serialize__: *const fn (*IteratorD_array, *State) callconv(.c) void,
    __deserialize__: *const fn (?*IteratorD_array, *State) callconv(.c) *IteratorD_array,
    __next__: *const fn (*IteratorD_array, *Word) callconv(.c) bool,

    pub const c_name = "struct B_IteratorD_arrayG_class";
    pub const c_fields = .{ .class = "" };
};

// The boxed protocol ABI. Indexing an array of a known element type uses the
// raw functions of array.h.
const MutIndexedD_array = opaque {
    pub const c_name = "struct B_MutIndexedD_array";

    pub fn __getitem__(_: ?*MutIndexedD_array, self: *Array, index: *common.Int) callconv(.c) Word {
        return self.__getitem__(index.val);
    }

    pub fn __setitem__(_: ?*MutIndexedD_array, self: *Array, index: *common.Int, value: Word) callconv(.c) ?*NoneType {
        return self.__setitem__(index.val, value);
    }
};

// struct B_CollectionD_array in the generated __builtin__.h
const CollectionD_array = extern struct {
    class: *const anyopaque,
    element: *Element,

    pub const c_name = "struct B_CollectionD_array";
    pub const c_fields = .{ .element = "W_ArrayElementD_AD_CollectionD_array" };

    pub fn __iter__(_: ?*CollectionD_array, self: *Array) callconv(.c) *common.Iterator {
        return @ptrCast(IteratorD_array.new(self));
    }

    // Grows the unboxed memory as the values come, so that each box can go
    // as soon as its value is in
    pub fn __fromiter__(wit: *CollectionD_array, iter_wit: ?*Iterable, iterable: Word) callconv(.c) *Array {
        const result = Array.new(wit.element, 0, null);
        const w = iter_wit orelse return result;
        if (iterable == null) return result;

        var capacity: usize = 0;
        const it = w.iter(iterable);
        while (it.next()) |value| {
            if (@as(u64, @intCast(result.length)) >= max_words or result.length == std.math.maxInt(i64))
                common.raise(&c.B_MemoryErrorG_methods, "array is too large");
            const needed: usize = @intCast(result.length + 1);
            if (needed > capacity) {
                var new_capacity: usize = if (capacity == 0) 16 else capacity;
                while (new_capacity < needed) {
                    if (new_capacity > max_words / 2) {
                        new_capacity = max_words;
                        break;
                    }
                    new_capacity *= 2;
                }
                // No barrier: this code allocated result and holds it
                const data = c.acton_realloc_atomic(result.data, new_capacity * @sizeOf(u64)) orelse
                    common.raise(&c.B_MemoryErrorG_methods, "memory allocation failed");
                result.data = @ptrCast(@alignCast(data));
                capacity = new_capacity;
            }
            const i: usize = @intCast(result.length);
            switch (result.kind) {
                .int => result.ints()[i] = intOf(value),
                .float => result.floats()[i] = floatOf(value),
            }
            result.length += 1;
        }
        return result;
    }

    pub fn __len__(_: ?*CollectionD_array, self: *Array) callconv(.c) i64 {
        return self.length;
    }
};

// The compiler supplies the inherited methods through CollectionD_array.
const ContainerD_array = extern struct {
    class: *const anyopaque,
    parents: [3]*anyopaque,
    element: *Element,
    eq: *Eq,

    pub const c_name = "struct B_ContainerD_array";
    pub const c_fields = .{
        .parents = [_][]const u8{ "W_EqD_AD_Container", "", "" },
        .element = "W_ArrayElementD_AD_ContainerD_array",
        .eq = "W_EqD_AD_ContainerD_array",
    };

    pub fn __contains__(wit: *ContainerD_array, self: *Array, value: Word) callconv(.c) bool {
        var i: i64 = 0;
        while (i < self.length) : (i += 1) {
            if (wit.eq.eq(self.__getitem__(i), value)) return true;
        }
        return false;
    }

    pub fn __containsnot__(wit: *ContainerD_array, self: *Array, value: Word) callconv(.c) bool {
        return !__contains__(wit, self, value);
    }
};

// struct B_ShowD_array in the generated __builtin__.h
const ShowD_array = extern struct {
    class: *const anyopaque,
    element: *Element,
    show: *Show,

    pub const c_name = "struct B_ShowD_array";
    pub const c_fields = .{
        .element = "W_ArrayElementD_AD_ShowD_array",
        .show = "W_ShowD_AD_ShowD_array",
    };

    pub fn __str__(w: *ShowD_array, self: *Array) callconv(.c) *Str {
        return self.text(w.show);
    }

    pub fn __repr__(w: *ShowD_array, self: *Array) callconv(.c) *Str {
        return self.text(w.show);
    }
};

const BoolD_array = opaque {
    pub const c_name = "struct B_BoolD_array";

    pub fn __bool__(_: ?*BoolD_array, self: *Array) callconv(.c) bool {
        return self.bool();
    }
};

// struct B_ArrayElement in the generated __builtin__.h, whose class tells the
// element type
const Element = extern struct {
    class: *const anyopaque,

    pub const c_name = "struct B_ArrayElement";
};

// The most words that the memory of an array can hold
const max_words = std.math.maxInt(usize) / @sizeOf(u64);

fn kindFor(wit: *Element) ElementKind {
    if (wit.class == @as(*const anyopaque, &c.B_ArrayElementD_intG_methods)) return .int;
    if (wit.class == @as(*const anyopaque, &c.B_ArrayElementD_floatG_methods)) return .float;
    common.raise(&c.B_ValueErrorG_methods, "array element type must be int or float");
}

// The values of x, a box of int or float: fromB_int and fromB_float
fn intOf(x: Word) i64 {
    return @as(*common.Int, @ptrCast(@alignCast(x.?))).val;
}

fn floatOf(x: Word) f64 {
    return @as(*Float, @ptrCast(@alignCast(x.?))).val;
}

// What this file uses of C
pub const c = struct {
    pub extern var B_arrayG_methods: Class;
    pub extern var B_IteratorG_methods: Class;
    pub extern var B_ArrayElementD_intG_methods: Class;
    pub extern var B_ArrayElementD_floatG_methods: Class;
    pub extern var B_ShowD_intG_methods: Class;
    pub extern var B_ShowD_floatG_methods: Class;
    pub extern var B_ValueErrorG_methods: Class;
    pub extern var B_MemoryErrorG_methods: Class;

    pub extern fn @"$add_header"(class_id: c_int, blob_size: i64, state: *State) *Row;
    pub extern fn acton_realloc_atomic(ptr: ?*anyopaque, size: usize) ?*anyopaque;
    pub extern fn B_strD_join_par(lpar: c_char, elems: *common.List, rpar: c_char) *Str;
    pub extern fn actStrFlatten(s: *Str) *Str;
};

// What this file exports
pub const c_exports = .{
    .{ "B_arrayG_new", &Array.new },
    .{ "B_arrayD_", Array },
    .{ "B_array_index_error", &Array.indexError },
    .{ "B_array_bool", &Array.bool },
    .{ "B_array_str", &Array.text },
    .{ "B_IteratorD_arrayG_methods", &IteratorD_array.methods },
    .{ "B_IteratorD_arrayG_new", &IteratorD_array.new },
    .{ "B_MutIndexedD_arrayD_", MutIndexedD_array },
    .{ "B_CollectionD_arrayD_", CollectionD_array },
    .{ "B_ContainerD_arrayD_", ContainerD_array },
    .{ "B_ShowD_arrayD_", ShowD_array },
    .{ "B_BoolD_arrayD_", BoolD_array },
};

comptime {
    common.exportAll(@This());
}
