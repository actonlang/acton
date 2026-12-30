// The type slice: normalize_slice, which the sequences call to slice, and the
// constructor, __init__, serialization, str and repr of slice.
//
// slice.h is what C sees of slice: the struct and the declarations of what
// this file exports. ../c_checks.zig checks them against the Zig code.
//
// A raise longjmps out of the Zig frames that called it. Zig knows nothing of
// that, so no defer or errdefer may wait in a function that can raise.

const std = @import("std");
const common = @import("common.zig");

const Word = common.Word;
const Class = common.Class;
const Str = common.Str;
const State = common.State;
const Row = common.Row;
const NoneType = common.Opaque("struct B_NoneType");

// SLICE_ID in registration.h
pub const serial_id = 18;

pub const c_values = .{.{ "SLICE_ID", serial_id }};

// struct B_slice in slice.h. A part that is None is null.
pub const Slice = extern struct {
    class: *Class,
    start: ?*i64,
    stop: ?*i64,
    step: ?*i64,

    pub const c_name = "struct B_slice";
};

// What this file uses of C
pub const c = struct {
    pub extern var B_sliceG_methods: Class;
    pub extern var B_ValueErrorG_methods: Class;

    pub extern fn @"$add_header"(class_id: c_int, blob_size: i64, state: *State) *Row;
};

// Normalizes the slice slc of a sequence of len elements, so that
// - start, from 0 to len, is the starting position
// - stop, from 0 to len, is the ending position, not included
// - step is the step size, which may be negative
// - slen is the number of elements in the slice.
// A step of 0 raises ValueError.
fn normalize(slc: *Slice, len: i64, slen: *i64, start: *i64, stop: *i64, step: *i64) callconv(.c) void {
    step.* = if (slc.step) |s| s.* else 1;
    if (step.* == 0) common.raise(&c.B_ValueErrorG_methods, "step size 0 in slice");
    start.* = if (slc.start) |s| position(s.*, len, step.*) else if (step.* > 0) 0 else len - 1;
    stop.* = if (slc.stop) |s| position(s.*, len, step.*) else if (step.* > 0) len else -1;
    if ((step.* > 0 and start.* >= stop.*) or (step.* < 0 and start.* <= stop.*)) {
        slen.* = 0;
    } else {
        const d = stop.* - start.*;
        slen.* = @divTrunc(d, step.*) + @intFromBool(@rem(d, step.*) != 0);
    }
}

// The position of index i in a sequence of len elements. An index below -len
// points before the first element. With a backward step that position is -1:
// as a start it gives an empty slice, and as a stop the slice runs through
// the first element. With a forward step it is 0.
fn position(i: i64, len: i64, step: i64) i64 {
    if (i >= 0) return if (i < len) i else len - 1 + @intFromBool(step > 0);
    if (i >= -len) return len + i;
    return if (step < 0) -1 else 0;
}

// A cell that holds a part of a slice
fn cell(x: i64) *i64 {
    const p = common.alloc(i64);
    p.* = x;
    return p;
}

// B_sliceG_new
fn new(start: ?*common.Int, stop: ?*common.Int, step: ?*common.Int) callconv(.c) *Slice {
    const self = common.cleared(Slice, .normal, &c.B_sliceG_methods);
    _ = Methods.__init__(self, start, stop, step);
    return self;
}

fn isTrue(_: *Slice) callconv(.c) bool {
    return true;
}

// B_slice_str and B_slice_repr, which are the same. A part that is None is
// read through its null pointer, as in C.
fn text(s: *Slice) callconv(.c) *Str {
    const start: c_longlong = s.start.?.*;
    const stop: c_longlong = s.stop.?.*;
    const step: c_longlong = s.step.?.*;
    return common.c.@"$FORMAT"("Slice [%lld:%lld:%lld]", start, stop, step);
}

// B_sliceD_: the methods of the class
const Methods = struct {
    // Returns None, which is NULL
    pub fn __init__(self: *Slice, start: ?*common.Int, stop: ?*common.Int, step: ?*common.Int) callconv(.c) ?*NoneType {
        self.start = if (start) |x| cell(x.val) else null;
        self.stop = if (stop) |x| cell(x.val) else null;
        self.step = if (step) |x| cell(x.val) else null;
        return null;
    }

    // One row of the three parts. A part that is None is read through its
    // null pointer, as in C.
    pub fn __serialize__(self: *Slice, state: *State) callconv(.c) void {
        const row = c.@"$add_header"(serial_id, 3, state);
        row.blob()[0] = @ptrFromInt(@as(usize, @bitCast(self.start.?.*)));
        row.blob()[1] = @ptrFromInt(@as(usize, @bitCast(self.stop.?.*)));
        row.blob()[2] = @ptrFromInt(@as(usize, @bitCast(self.step.?.*)));
    }

    pub fn __deserialize__(_: ?*Slice, state: *State) callconv(.c) *Slice {
        const row = state.takeRow();
        return common.new(Slice{
            .class = &c.B_sliceG_methods,
            .start = cell(@bitCast(@intFromPtr(row.blob()[0]))),
            .stop = cell(@bitCast(@intFromPtr(row.blob()[1]))),
            .step = cell(@bitCast(@intFromPtr(row.blob()[2]))),
        });
    }
};

// B_ShowD_slice
const Show = struct {
    const W = common.Opaque("struct B_ShowD_slice");

    pub fn __str__(_: ?*W, s: *Slice) callconv(.c) *Str {
        return text(s);
    }

    pub fn __repr__(_: ?*W, s: *Slice) callconv(.c) *Str {
        return text(s);
    }
};

// B_BoolD_slice
const BoolWitness = struct {
    const W = common.Opaque("struct B_BoolD_slice");

    pub fn __bool__(_: ?*W, _: *Slice) callconv(.c) bool {
        return true;
    }
};

// What this file exports
pub const c_exports = .{
    .{ "B_sliceD_", Methods },
    .{ "B_ShowD_sliceD_", Show },
    .{ "B_BoolD_sliceD_", BoolWitness },
    .{ "B_sliceG_new", &new },
    .{ "B_slice_bool", &isTrue },
    .{ "B_slice_str", &text },
    .{ "B_slice_repr", &text },
    .{ "normalize_slice", &normalize },
};

comptime {
    common.exportAll(@This());
}
