// The NotImplemented bodies of fixedarray.act: FixedArray with its methods,
// and the helpers that generated code calls. A FixedArray holds its elements
// in an array of base.

const acton = @import("acton_zig");
const common = acton.common;
const wbar = acton.wbar;

const Word = common.Word;
const Class = common.Class;
const State = common.State;
const Str = common.Str;
const Iterator = common.Iterator;
const Iterable = common.Iterable;
const Array = acton.array.Array;
const Element = common.Opaque("struct B_ArrayElement");
const NoneType = common.Opaque("struct B_NoneType");

pub const FixedArray = extern struct {
    class: *const anyopaque,
    elements: ?*Element,
    storage: ?*Array,

    pub const c_opaque = "struct stdQ_fixedarrayQ_FixedArray";
    pub const c_fields = .{ .elements = "W_ArrayElementD_A" };

    pub fn __init__(self: ?*FixedArray, elements: *Element, length: i64, initial: Word, values: ?*Iterator) ?*NoneType {
        const fa = checked(self);
        if (fa.storage != null) ValueError.raise("FixedArray is already initialized", .{});
        if (values != null and initial != null) ValueError.raise("Specify either an initial value or an iterator", .{});

        const storage = c.B_arrayG_new(elements, length, initial);
        if (values) |it| {
            var index: i64 = 0;
            while (index < length) : (index += 1) {
                const element = it.next() orelse ValueError.raise("FixedArray length mismatch", .{});
                _ = c.B_arrayD___setitem__(storage, index, element);
            }
            if (it.next() != null) ValueError.raise("FixedArray length mismatch", .{});
        }
        wbar.store(&fa.elements, elements);
        wbar.store(&fa.storage, storage);
        return null;
    }

    pub fn _at(self: ?*FixedArray, index: i64) Word {
        return c.B_arrayD___getitem__(storageOf(self), index);
    }

    pub fn _length(self: ?*FixedArray) i64 {
        return storageOf(self).length;
    }

    pub fn _iterator(self: ?*FixedArray) *Iterator {
        return @ptrCast(c.B_IteratorD_arrayG_new(storageOf(self)));
    }

    pub fn __serialize__(self: *FixedArray, state: *State) void {
        common.stepSerialize(self.elements, state);
        common.stepSerialize(storageOf(self), state);
    }

    pub fn __deserialize__(restored: ?*FixedArray, state: ?*State) *FixedArray {
        const fa = restored orelse fa: {
            const fa = common.cleared(FixedArray, comptime common.kindOf(FixedArray), &c.stdQ_fixedarrayQ_FixedArrayG_methods);
            c.@"$dregister"(fa, state orelse return fa);
            break :fa fa;
        };
        wbar.store(&fa.elements, @ptrCast(common.stepDeserialize(state.?)));
        wbar.store(&fa.storage, @ptrCast(@alignCast(common.stepDeserialize(state.?))));
        return fa;
    }

    // What generated code calls for an array of floats without a witness

    pub fn getFloat(self: ?*FixedArray, index: i64) f64 {
        const storage = storageOf(self);
        if (index < 0 or index >= storage.length) c.B_array_index_error(index);
        return floats(storage)[@intCast(index)];
    }

    pub fn fromVector(values: @Vector(8, f64)) *FixedArray {
        const fa = c.stdQ_fixedarrayQ_FixedArrayG_new(&c.B_ArrayElementD_floatG_instance, 8, null, null);
        floats(fa.storage.?)[0..8].* = values;
        return fa;
    }

    pub fn toVector(self: ?*FixedArray) @Vector(8, f64) {
        const storage = tryStorage(self) orelse ValueError.raise("Expected eight floats in FixedArray", .{});
        if (storage.kind != .float or storage.length != 8) ValueError.raise("Expected eight floats in FixedArray", .{});
        return floats(storage)[0..8].*;
    }
};

// struct stdQ_fixedarrayQ_CollectionD_FixedArray in the generated header of
// the module: the Collection witness of a FixedArray, with the element type
// and length of its arrays
pub const CollectionD_FixedArray = extern struct {
    class: *const anyopaque,
    elements: *Element,
    length: i64,

    pub const c_name = "struct stdQ_fixedarrayQ_CollectionD_FixedArray";
    pub const c_fields = .{ .elements = "W_ArrayElementD_AD_CollectionD_FixedArray", .length = "W_length_ND_stored" };

    pub fn __fromiter__(witness: *CollectionD_FixedArray, iterable: *Iterable, values: Word) *FixedArray {
        return c.stdQ_fixedarrayQ_FixedArrayG_new(witness.elements, witness.length, null, iterable.iter(values));
    }
};

// What this file uses of C and of base
pub const c = struct {
    pub extern var stdQ_fixedarrayQ_FixedArrayG_methods: Class;
    pub extern var B_ArrayElementD_floatG_instance: Element;
    pub extern fn stdQ_fixedarrayQ_FixedArrayG_new(elements: *Element, length: i64, initial: Word, values: ?*Iterator) *FixedArray;
    pub extern fn B_arrayG_new(elements: *Element, length: i64, initial: Word) *Array;
    pub extern fn B_arrayD___getitem__(self: *Array, index: i64) Word;
    pub extern fn B_arrayD___setitem__(self: *Array, index: i64, value: Word) ?*NoneType;
    pub extern fn B_IteratorD_arrayG_new(src: *Array) *acton.array.IteratorD_array;
    pub extern fn B_array_index_error(index: i64) noreturn;
    pub extern fn @"$dregister"(obj: Word, state: *State) void;
};

const ValueError = common.ValueError;

fn hasLayout(self: ?*FixedArray) bool {
    const s = self orelse return false;
    return s.class == @as(*const anyopaque, &c.stdQ_fixedarrayQ_FixedArrayG_methods);
}

fn checked(self: ?*FixedArray) *FixedArray {
    if (!hasLayout(self)) ValueError.raise("FixedArray has an opaque storage layout", .{});
    return self.?;
}

fn storageOf(self: ?*FixedArray) *Array {
    return checked(self).storage orelse ValueError.raise("FixedArray is not initialized", .{});
}

fn floats(storage: *Array) [*]f64 {
    return @ptrCast(storage.data.?);
}

fn tryStorage(self: ?*FixedArray) ?*Array {
    return if (hasLayout(self)) self.?.storage else null;
}
