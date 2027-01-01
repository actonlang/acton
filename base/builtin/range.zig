// The type range: its constructor, __init__, __next__, serialization, str and
// repr, and the ValueError for a step of zero.
//
// range.h is what C sees of range: the struct and what generated C inlines
// for a for loop over a range, $rangeD_U_init, $rangeD_U_new and
// $rangeD_U__next_i64, and the declarations of what this file exports.
// ../c_checks.zig checks them against the Zig code.
//
// A raise longjmps out of the Zig frames that called it. Zig knows nothing of
// that, so no defer or errdefer may wait in a function that can raise.

const std = @import("std");
const common = @import("common.zig");
const int = @import("int.zig");
const serialize = @import("serialize.zig");

const Word = common.Word;
const Class = common.Class;
const Str = common.Str;
const State = common.State;
const Row = common.Row;
const NoneType = common.Opaque("struct B_NoneType");

// RANGE_ID in registration.h
const serial_id = 10;

pub const c_values = .{.{ "RANGE_ID", serial_id }};

// struct B_range in range.h: the next value less step, the step and the
// number of values left
pub const Range = extern struct {
    class: *Class,
    nxt: i64,
    step: i64,
    remaining: u64,

    pub const c_name = "struct B_range";

    fn new(start: i64, stop: ?*common.Int, step: i64) callconv(.c) *Range {
        const self: *Range = @ptrCast(@alignCast(common.make(.pointer_free, &c.B_rangeG_methods, @sizeOf(Range))));
        _ = self.__init__(start, stop, step);
        return self;
    }

    // range(stop) when stop is None. Returns None, which is NULL.
    pub fn __init__(self: *Range, start: i64, stop: ?*common.Int, step: i64) callconv(.c) ?*NoneType {
        if (stop) |s| self.init(start, s.val, step) else self.init(0, start, step);
        return null;
    }

    // $rangeD_U_init in range.h, which generated C inlines, as generated Zig
    // inlines this for a loop: keep the two in step. A range holds no heap
    // pointers, so it is allocated pointer-free and not zeroed: this writes
    // every field. start and stop may lie at the edges of int: the span is
    // computed in u64, which holds the distance between any two i64 and the
    // size of minInt(i64). range(minInt(i64), maxInt(i64)) has 2^64 - 1 values.
    pub inline fn init(self: *Range, start: i64, stop: i64, step: i64) void {
        if (step == 0) common.c.@"$RAISE"(&c.B_range_zero_step_error);
        const first: u64 = @bitCast(start);
        const last: u64 = @bitCast(stop);
        const by: u64 = @bitCast(step);
        self.class = &c.B_rangeG_methods;
        self.step = step;
        // next adds step
        self.nxt = start -% step;
        self.remaining = if (step > 0)
            (if (start < stop) (last -% first -% 1) / by + 1 else 0)
        else
            (if (start > stop) (first -% last -% 1) / (0 -% by) + 1 else 0);
    }

    // As $rangeD_U__next_i64 in range.h
    pub inline fn next(self: *Range) ?i64 {
        if (self.remaining == 0) return null;
        self.remaining -= 1;
        self.nxt +%= self.step;
        return self.nxt;
    }

    pub fn __next__(self: *Range, out: *Word) callconv(.c) bool {
        out.* = int.boxed(self.next() orelse return false);
        return true;
    }

    // RANGE_ID is not above ITEM_ID, so $step_serialize writes no row for a
    // range and leaves it all to this method. A range is one row that holds
    // its three fields, or a row that refers back to that row when the range
    // was serialized before: a range is an iterator, so two references to
    // one range must give one range back.
    pub fn __serialize__(self: *Range, state: *State) callconv(.c) void {
        if (serialize.serializedBefore(self, serial_id, state)) return;
        const row = c.@"$add_header"(serial_id, 3, state);
        row.blob()[0] = @ptrFromInt(@as(usize, @bitCast(self.nxt)));
        row.blob()[1] = @ptrFromInt(@as(usize, @bitCast(self.step)));
        row.blob()[2] = @ptrFromInt(@as(usize, @bitCast(self.remaining)));
    }

    pub fn __deserialize__(_: ?*Range, state: *State) callconv(.c) *Range {
        const row = state.takeRow();
        if (serialize.restoredBefore(row, state)) |x| return @ptrCast(@alignCast(x));
        if (row.blob_size != 3) common.raise(&c.B_ValueErrorG_methods, "invalid serialized range");
        const res = common.new(Range{
            .class = &c.B_rangeG_methods,
            .nxt = @bitCast(@intFromPtr(row.blob()[0])),
            .step = @bitCast(@intFromPtr(row.blob()[1])),
            .remaining = @bitCast(@intFromPtr(row.blob()[2])),
        });
        serialize.register(res, state);
        return res;
    }

    fn @"bool"(_: *Range) callconv(.c) bool {
        return true;
    }

    // str and repr, which are the same
    fn text(self: *Range) callconv(.c) *Str {
        return common.strPrint("<range object at 0x{x}>", .{@intFromPtr(self)});
    }

    // B_range_zero_step_error, which $rangeD_U_init in range.h raises, as
    // STATIC_EXCEPTION in exceptions.h makes it
    var zero_step_error: common.Exception = .{
        .class = &c.B_ValueErrorG_methods,
        .error_message = &zero_step_message,
        .exception_show = &common.c.B_ShowD_BaseExceptionG_instance,
    };
    const zero_step_message = common.staticStr("range() step size must not be zero");
};

const ShowD_range = opaque {
    pub const c_name = "struct B_ShowD_range";

    pub fn __str__(_: ?*ShowD_range, self: *Range) callconv(.c) *Str {
        return self.text();
    }

    pub fn __repr__(_: ?*ShowD_range, self: *Range) callconv(.c) *Str {
        return self.text();
    }
};

const BoolD_range = opaque {
    pub const c_name = "struct B_BoolD_range";

    pub fn __bool__(_: ?*BoolD_range, self: *Range) callconv(.c) bool {
        return self.bool();
    }
};

// What this file uses of C
pub const c = struct {
    pub extern var B_range_zero_step_error: common.Exception;
    pub extern var B_rangeG_methods: Class;
    pub extern var B_ValueErrorG_methods: Class;

    pub extern fn @"$add_header"(class_id: c_int, blob_size: i64, state: *State) *Row;
};

// What this file exports
pub const c_exports = .{
    .{ "B_rangeG_new", &Range.new },
    .{ "B_rangeD_", Range },
    .{ "B_range_bool", &Range.bool },
    .{ "B_range_str", &Range.text },
    .{ "B_range_repr", &Range.text },
    .{ "B_range_zero_step_error", &Range.zero_step_error },
    .{ "B_ShowD_rangeD_", ShowD_range },
    .{ "B_BoolD_rangeD_", BoolD_range },
};

comptime {
    common.exportAll(@This());
}
