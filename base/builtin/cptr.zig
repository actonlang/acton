// The builtin cptr: its box functions, serialization, str and repr and the
// methods of its Eq and Show witnesses.
//
// cptr.h is what C sees of it and tells how a cptr lives in Acton values.
// ../c_checks.zig checks it against the Zig code.

const common = @import("common.zig");
const registration = @import("registration.zig");

const Word = common.Word;
const Class = common.Class;
const Str = common.Str;
const State = common.State;

const serial_id = registration.id("CPTR_ID");

// struct B_cptr in cptr.h
pub const Cptr = extern struct {
    class: *Class,
    val: ?*anyopaque,

    pub const c_name = "struct B_cptr";
};

// What this file uses of C
pub const c = struct {
    pub extern var B_cptrG_methods: Class;

    pub extern fn @"$val_serialize"(class_id: c_int, val: *anyopaque, state: *State) void;
    pub extern fn @"$val_deserialize"(state: *State) Word;
};

// str and repr never show the address, so that they are the same in every run
const cptr_text = common.staticStr("cptr(...)");

fn text(_: *Cptr) callconv(.c) *Str {
    return @constCast(&cptr_text);
}

// None for NULL, otherwise a box of the normal kind, which the collector scans
// whole, so that the box of a pointer to GC memory keeps that memory alive
fn box(p: ?*anyopaque) callconv(.c) ?*Cptr {
    const v = p orelse return null;
    const res = common.cleared(Cptr, .normal, &c.B_cptrG_methods);
    res.val = v;
    return res;
}

// NULL for None
fn unbox(p: ?*Cptr) callconv(.c) ?*anyopaque {
    return if (p) |b| b.val else null;
}

// B_cptrD_: the methods of the class
const Methods = struct {
    // The row holds a zero word, see valSize in serialize.zig
    pub fn __serialize__(self: *Cptr, state: *State) callconv(.c) void {
        c.@"$val_serialize"(serial_id, @ptrCast(&self.val), state);
    }

    // A pointer comes back NULL, and the box of NULL is None
    pub fn __deserialize__(_: ?*Cptr, state: *State) callconv(.c) ?*Cptr {
        _ = c.@"$val_deserialize"(state);
        return null;
    }
};

// B_EqD_cptr
const Eq = struct {
    const W = common.Opaque("struct B_EqD_cptr");

    pub fn __eq__(_: ?*W, a: *Cptr, b: *Cptr) callconv(.c) bool {
        return a.val == b.val;
    }
};

// B_ShowD_cptr
const Show = struct {
    const W = common.Opaque("struct B_ShowD_cptr");

    pub fn __str__(_: ?*W, self: *Cptr) callconv(.c) *Str {
        return text(self);
    }

    pub fn __repr__(_: ?*W, self: *Cptr) callconv(.c) *Str {
        return text(self);
    }
};

pub const c_exports = .{
    .{ "B_cptrD_", Methods },
    .{ "B_EqD_cptrD_", Eq },
    .{ "B_ShowD_cptrD_", Show },
    .{ "toB_cptr", &box },
    .{ "fromB_cptr", &unbox },
    .{ "B_cptr_str", &text },
    .{ "B_cptr_repr", &text },
};

comptime {
    common.exportAll(c_exports);
}
