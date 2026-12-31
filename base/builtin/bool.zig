// The type bool: its two boxes B_True and B_False, its constructor, __init__,
// serialization, str and repr and the protocol witness methods.
//
// bool.h is what C sees of bool: the box struct, the box functions, which
// generated C inlines, and the declarations of what this file exports.
// ../c_checks.zig checks them against the Zig code.

const std = @import("std");
const common = @import("common.zig");

const Word = common.Word;
const Class = common.Class;
const Str = common.Str;
const State = common.State;
const NoneType = common.Opaque("struct B_NoneType");
const Value = common.Opaque("struct B_value");

// BOOL_ID in registration.h
const serial_id = 5;

pub const c_values = .{.{ "BOOL_ID", serial_id }};

// struct B_bool in bool.h
pub const Bool = extern struct {
    class: *Class,
    val: bool,

    pub const c_name = "struct B_bool";

    // The only boxes of bool, which toB_bool in bool.h returns. Nothing writes
    // them. The casts are for C, where a B_bool points to a struct that is not
    // const.
    const true_box: Bool = .{ .class = &c.B_boolG_methods, .val = true };
    const false_box: Bool = .{ .class = &c.B_boolG_methods, .val = false };
    const B_True: *Bool = @constCast(&true_box);
    const B_False: *Bool = @constCast(&false_box);

    pub inline fn box(b: bool) *Bool {
        return if (b) B_True else B_False;
    }

    // The truth of x by witness wit
    fn new(wit: *common.Bool, x: Word) callconv(.c) bool {
        return wit.isTrue(x);
    }

    // Returns None, which is NULL
    pub fn __init__(self: *Bool, wit: *common.Bool, x: Word) callconv(.c) ?*NoneType {
        self.val = new(wit, x);
        return null;
    }

    pub fn __serialize__(self: *Bool, state: *State) callconv(.c) void {
        c.@"$val_serialize"(serial_id, &self.val, state);
    }

    // The value comes back as a word, which is true if it is not 0
    pub fn __deserialize__(_: ?*Bool, state: *State) callconv(.c) *Bool {
        return box(@intFromPtr(c.@"$val_deserialize"(state)) != 0);
    }

    const true_str = common.staticStr("True");
    const false_str = common.staticStr("False");

    // str and repr, which are the same
    fn text(self: *Bool) callconv(.c) *Str {
        return @constCast(if (self.val) &true_str else &false_str);
    }
};

const ShowD_bool = opaque {
    pub const c_name = "struct B_ShowD_bool";

    pub fn __str__(_: ?*ShowD_bool, x: *Bool) callconv(.c) *Str {
        return x.text();
    }

    pub fn __repr__(_: ?*ShowD_bool, x: *Bool) callconv(.c) *Str {
        return x.text();
    }
};

// As B_bool_bool in bool.h
const BoolD_bool = opaque {
    pub const c_name = "struct B_BoolD_bool";

    pub fn __bool__(_: ?*BoolD_bool, x: *Bool) callconv(.c) bool {
        return x.val;
    }
};

// Hashable gives ne from __eq__
const HashableD_bool = opaque {
    pub const c_name = "struct B_HashableD_bool";

    pub fn __eq__(_: ?*HashableD_bool, a: *Bool, b: *Bool) callconv(.c) bool {
        return a.val == b.val;
    }

    // The byte of the value
    pub fn hash(_: ?*HashableD_bool, a: *Bool, h: *common.Hasher) callconv(.c) ?*NoneType {
        h.wyhash.update(std.mem.asBytes(&a.val));
        return null;
    }
};

// $default__bool__: the truth of a value of a class without __bool__
fn defaultBool(_: ?*Value) callconv(.c) bool {
    return true;
}

// What this file uses of C
pub const c = struct {
    pub extern var B_boolG_methods: Class;

    pub extern fn @"$val_serialize"(class_id: c_int, val: *anyopaque, state: *State) void;
    pub extern fn @"$val_deserialize"(state: *State) Word;
};

// What this file exports
pub const c_exports = .{
    .{ "B_True", &Bool.B_True },
    .{ "B_False", &Bool.B_False },
    .{ "B_boolG_new", &Bool.new },
    .{ "B_boolD_", Bool },
    .{ "B_bool_str", &Bool.text },
    .{ "B_bool_repr", &Bool.text },
    .{ "B_ShowD_boolD_", ShowD_bool },
    .{ "B_BoolD_boolD_", BoolD_bool },
    .{ "B_HashableD_boolD_", HashableD_bool },
    .{ "$default__bool__", &defaultBool },
};

comptime {
    common.exportAll(@This());
}
