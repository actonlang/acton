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
};

// What this file uses of C
pub const c = struct {
    pub extern var B_boolG_methods: Class;

    pub extern fn @"$val_serialize"(class_id: c_int, val: *anyopaque, state: *State) void;
    pub extern fn @"$val_deserialize"(state: *State) Word;
};

// The only boxes of bool, which toB_bool in bool.h returns. Nothing writes
// them. The casts are for C, where a B_bool points to a struct that is not
// const.
const true_box: Bool = .{ .class = &c.B_boolG_methods, .val = true };
const false_box: Bool = .{ .class = &c.B_boolG_methods, .val = false };
const B_True: *Bool = @constCast(&true_box);
const B_False: *Bool = @constCast(&false_box);

const true_str = common.staticStr("True");
const false_str = common.staticStr("False");

pub inline fn box(b: bool) *Bool {
    return if (b) B_True else B_False;
}

// B_boolG_new: the truth of x by witness wit
fn new(wit: *common.Bool, x: Word) callconv(.c) bool {
    return wit.isTrue(x);
}

// B_bool_str and B_bool_repr, which are the same
fn text(x: *Bool) callconv(.c) *Str {
    return @constCast(if (x.val) &true_str else &false_str);
}

// $default__bool__: the truth of a value of a class without __bool__
fn defaultBool(_: ?*Value) callconv(.c) bool {
    return true;
}

// B_boolD_: the methods of the class
const Methods = struct {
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
};

// B_ShowD_bool
const Show = struct {
    const W = common.Opaque("struct B_ShowD_bool");

    pub fn __str__(_: ?*W, x: *Bool) callconv(.c) *Str {
        return text(x);
    }

    pub fn __repr__(_: ?*W, x: *Bool) callconv(.c) *Str {
        return text(x);
    }
};

// B_BoolD_bool, as B_bool_bool in bool.h
const BoolWitness = struct {
    const W = common.Opaque("struct B_BoolD_bool");

    pub fn __bool__(_: ?*W, x: *Bool) callconv(.c) bool {
        return x.val;
    }
};

// B_HashableD_bool. Hashable gives ne from __eq__.
const Hashable = struct {
    const W = common.Opaque("struct B_HashableD_bool");

    pub fn __eq__(_: ?*W, a: *Bool, b: *Bool) callconv(.c) bool {
        return a.val == b.val;
    }

    // The byte of the value
    pub fn hash(_: ?*W, a: *Bool, h: *common.Hasher) callconv(.c) ?*NoneType {
        h.wyhash.update(std.mem.asBytes(&a.val));
        return null;
    }
};

// What this file exports
pub const c_exports = .{
    .{ "B_HashableD_boolD_", Hashable },
    .{ "B_boolD_", Methods },
    .{ "B_ShowD_boolD_", Show },
    .{ "B_BoolD_boolD_", BoolWitness },
    .{ "B_boolG_new", &new },
    .{ "B_bool_str", &text },
    .{ "B_bool_repr", &text },
    .{ "$default__bool__", &defaultBool },
    .{ "B_True", &B_True },
    .{ "B_False", &B_False },
};

comptime {
    common.exportAll(c_exports);
}
