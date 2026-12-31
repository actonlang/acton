// $Cell: a box of one value.
//
// cell.h is what C sees of it: the structs and the declarations of what this
// file exports. ../c_checks.zig checks them against the Zig code.

const common = @import("common.zig");
const serialize = @import("serialize.zig");
const wbar = @import("../rts/wbar.zig");

const Word = common.Word;
const Class = common.Class;
const State = common.State;
const NoneType = common.Opaque("struct B_NoneType");

// struct $Cell in cell.h
pub const Cell = extern struct {
    class: *const Methods,
    cell: Word,

    pub const c_name = "struct $Cell";

    // struct $CellG_class in cell.h
    const Methods = extern struct {
        class: Class,
        __init__: *const fn (*Cell, Word) callconv(.c) ?*NoneType,
        __serialize__: *const fn (*Cell, *State) callconv(.c) void,
        __deserialize__: *const fn (?*Cell, ?*State) callconv(.c) *Cell,

        pub const c_name = "struct $CellG_class";
        pub const c_fields = .{ .class = "" };
    };

    var methods: Methods = .{
        .class = .{ .name = "$Cell", .descriptor = common.descriptor(Cell), .superclass = &c.B_ExceptionG_methods },
        .__init__ = &__init__,
        .__serialize__ = &__serialize__,
        .__deserialize__ = &__deserialize__,
    };

    // A cell is of the normal kind, which the collector scans whole
    fn fresh() *Cell {
        return common.cleared(Cell, .normal, &methods);
    }

    fn new(value: Word) callconv(.c) *Cell {
        const self = fresh();
        _ = methods.__init__(self, value);
        return self;
    }

    // Returns None, which is NULL. self is new, so its field needs no write
    // barrier.
    fn __init__(self: *Cell, value: Word) callconv(.c) ?*NoneType {
        self.cell = value;
        return null;
    }

    fn __serialize__(self: *Cell, state: *State) callconv(.c) void {
        common.stepSerialize(self.cell, state);
    }

    // With neither a cell to restore nor a state, a new empty cell
    fn __deserialize__(restored: ?*Cell, state: ?*State) callconv(.c) *Cell {
        const self = restored orelse blk: {
            const s = state orelse return fresh();
            const cell = fresh();
            serialize.register(cell, s);
            break :blk cell;
        };
        wbar.store(&self.cell, common.stepDeserialize(state.?));
        return self;
    }
};

pub const c_values = .{
    // The kind of $DNEW, which fresh() uses for every new cell
    .{ "ACTON_GC_KIND(struct $Cell, $CellG_GCFIELDS)", @intFromEnum(common.Kind.normal) },
};

// What this file uses of C
pub const c = struct {
    pub extern var B_ExceptionG_methods: Class;
};

pub const c_exports = .{
    .{ "$CellG_methods", &Cell.methods },
    .{ "$CellG_new", &Cell.new },
};

comptime {
    common.exportAll(@This());
}
