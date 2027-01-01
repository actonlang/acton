// The type slice: Slice.of, normalize_slice in C, which the sequences call to
// slice, and the constructor, __init__, serialization, str and repr of slice.
//
// slice.h is what C sees of slice: the struct and the declarations of what
// this file exports. ../c_checks.zig checks them against the Zig code.
//
// A raise longjmps out of the Zig frames that called it. Zig knows nothing of
// that, so no defer or errdefer may wait in a function that can raise.

const common = @import("common.zig");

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
    class: *Class = &c.B_sliceG_methods,
    start: ?*i64,
    stop: ?*i64,
    step: ?*i64,

    pub const c_name = "struct B_slice";

    fn new(start: ?*common.Int, stop: ?*common.Int, step: ?*common.Int) callconv(.c) *Slice {
        const self = common.cleared(Slice, .normal, &c.B_sliceG_methods);
        _ = self.__init__(start, stop, step);
        return self;
    }

    // Returns None, which is NULL
    pub fn __init__(self: *Slice, start: ?*common.Int, stop: ?*common.Int, step: ?*common.Int) callconv(.c) ?*NoneType {
        self.start = if (start) |x| cell(x.val) else null;
        self.stop = if (stop) |x| cell(x.val) else null;
        self.step = if (step) |x| cell(x.val) else null;
        return null;
    }

    // A cell that holds a part of a slice
    fn cell(x: i64) *i64 {
        const p = common.alloc(i64);
        p.* = x;
        return p;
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

    fn @"bool"(_: *Slice) callconv(.c) bool {
        return true;
    }

    // str and repr, which are the same. A part that is None is read through
    // its null pointer, as in C.
    fn text(self: *Slice) callconv(.c) *Str {
        const start: c_longlong = self.start.?.*;
        const stop: c_longlong = self.stop.?.*;
        const step: c_longlong = self.step.?.*;
        return common.c.@"$FORMAT"("Slice [%lld:%lld:%lld]", start, stop, step);
    }

    // The part of a sequence that a slice takes
    pub const Part = struct {
        // The starting position, from 0 to the length of the sequence
        start: i64,
        // The ending position, from 0 to the length, not included
        stop: i64,
        // The step size, which may be negative
        step: i64,
        // The number of elements
        len: i64,

        // The index in the sequence of element i of the part
        pub inline fn at(part: Part, i: usize) usize {
            return @intCast(part.start + @as(i64, @intCast(i)) * part.step);
        }
    };

    // The part that the slice takes of a sequence of len elements. A step of 0
    // raises ValueError.
    pub inline fn of(self: *Slice, len: i64) Part {
        const step = if (self.step) |s| s.* else 1;
        if (step == 0) common.raise(&c.B_ValueErrorG_methods, "step size 0 in slice");
        const start = if (self.start) |s| position(s.*, len, step) else if (step > 0) 0 else len - 1;
        const stop = if (self.stop) |s| position(s.*, len, step) else if (step > 0) len else -1;
        const d = stop - start;
        const n = if ((step > 0 and d <= 0) or (step < 0 and d >= 0))
            0
        else
            @divTrunc(d, step) + @intFromBool(@rem(d, step) != 0);
        return .{ .start = start, .stop = stop, .step = step, .len = n };
    }

    fn normalize(self: *Slice, len: i64, slen: *i64, start: *i64, stop: *i64, step: *i64) callconv(.c) void {
        const part = self.of(len);
        slen.* = part.len;
        start.* = part.start;
        stop.* = part.stop;
        step.* = part.step;
    }

    // The position of index i in a sequence of len elements. An index below
    // -len points before the first element. With a backward step that position
    // is -1: as a start it gives an empty slice, and as a stop the slice runs
    // through the first element. With a forward step it is 0.
    fn position(i: i64, len: i64, step: i64) i64 {
        if (i >= 0) return if (i < len) i else len - 1 + @intFromBool(step > 0);
        if (i >= -len) return len + i;
        return if (step < 0) -1 else 0;
    }
};

const ShowD_slice = opaque {
    pub const c_name = "struct B_ShowD_slice";

    pub fn __str__(_: ?*ShowD_slice, s: *Slice) callconv(.c) *Str {
        return s.text();
    }

    pub fn __repr__(_: ?*ShowD_slice, s: *Slice) callconv(.c) *Str {
        return s.text();
    }
};

const BoolD_slice = opaque {
    pub const c_name = "struct B_BoolD_slice";

    pub fn __bool__(_: ?*BoolD_slice, s: *Slice) callconv(.c) bool {
        return s.bool();
    }
};

// What this file uses of C
pub const c = struct {
    pub extern var B_sliceG_methods: Class;
    pub extern var B_ValueErrorG_methods: Class;

    pub extern fn @"$add_header"(class_id: c_int, blob_size: i64, state: *State) *Row;
};

// What this file exports
pub const c_exports = .{
    .{ "B_sliceG_new", &Slice.new },
    .{ "B_sliceD_", Slice },
    .{ "B_slice_bool", &Slice.bool },
    .{ "B_slice_str", &Slice.text },
    .{ "B_slice_repr", &Slice.text },
    .{ "normalize_slice", &Slice.normalize },
    .{ "B_ShowD_sliceD_", ShowD_slice },
    .{ "B_BoolD_sliceD_", BoolD_slice },
};

comptime {
    common.exportAll(@This());
}
