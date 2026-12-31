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

    // None for NULL, otherwise a box of the normal kind, which the collector
    // scans whole, so that the box of a pointer to GC memory keeps that memory
    // alive
    fn box(p: ?*anyopaque) callconv(.c) ?*Cptr {
        const v = p orelse return null;
        const res = common.cleared(Cptr, .normal, &c.B_cptrG_methods);
        res.val = v;
        return res;
    }

    // NULL for None
    fn unbox(self: ?*Cptr) callconv(.c) ?*anyopaque {
        return if (self) |b| b.val else null;
    }

    // The row holds a zero word, see valSize in serialize.zig
    pub fn __serialize__(self: *Cptr, state: *State) callconv(.c) void {
        c.@"$val_serialize"(serial_id, @ptrCast(&self.val), state);
    }

    // A pointer comes back NULL, and the box of NULL is None
    pub fn __deserialize__(_: ?*Cptr, state: *State) callconv(.c) ?*Cptr {
        _ = c.@"$val_deserialize"(state);
        return null;
    }

    // str and repr, which never show the address, so that they are the same in
    // every run
    fn text(_: *Cptr) callconv(.c) *Str {
        return @constCast(&hidden);
    }

    const hidden = common.staticStr("cptr(...)");
};

const EqD_cptr = opaque {
    pub const c_name = "struct B_EqD_cptr";

    pub fn __eq__(_: ?*EqD_cptr, a: *Cptr, b: *Cptr) callconv(.c) bool {
        return a.val == b.val;
    }
};

const ShowD_cptr = opaque {
    pub const c_name = "struct B_ShowD_cptr";

    pub fn __str__(_: ?*ShowD_cptr, self: *Cptr) callconv(.c) *Str {
        return self.text();
    }

    pub fn __repr__(_: ?*ShowD_cptr, self: *Cptr) callconv(.c) *Str {
        return self.text();
    }
};

// What this file uses of C
pub const c = struct {
    pub extern var B_cptrG_methods: Class;

    pub extern fn @"$val_serialize"(class_id: c_int, val: *anyopaque, state: *State) void;
    pub extern fn @"$val_deserialize"(state: *State) Word;
};

// What this file exports
pub const c_exports = .{
    .{ "toB_cptr", &Cptr.box },
    .{ "fromB_cptr", &Cptr.unbox },
    .{ "B_cptrD_", Cptr },
    .{ "B_cptr_str", &Cptr.text },
    .{ "B_cptr_repr", &Cptr.text },
    .{ "B_EqD_cptrD_", EqD_cptr },
    .{ "B_ShowD_cptrD_", ShowD_cptr },
};

comptime {
    common.exportAll(@This());
}
