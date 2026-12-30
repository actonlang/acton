// The type of None: its class, its str and its serialization. None is NULL,
// so no object of the class is made but by B_NoneTypeG_new.
//
// none.h is what C sees of it: the structs and the declarations of what this
// file exports. ../c_checks.zig checks them against the Zig code.

const common = @import("common.zig");
const registration = @import("registration.zig");

const Word = common.Word;
const Class = common.Class;
const Str = common.Str;
const State = common.State;

const serial_id = registration.id("NONE_ID");

pub const c_values = .{
    .{ "ACTON_GC_KIND(struct B_NoneType, B_NoneTypeG_GCFIELDS)", @intFromEnum(common.kindOf(NoneType)) },
};

// struct B_NoneType in none.h
pub const NoneType = extern struct {
    class: *Class,

    pub const c_name = "struct B_NoneType";

    // struct B_NoneTypeG_class in none.h
    const Methods = extern struct {
        class: Class,
        __init__: *const fn (Word) callconv(.c) void,
        __serialize__: *const fn (?*NoneType, *State) callconv(.c) void,
        __deserialize__: *const fn (?*NoneType, *State) callconv(.c) ?*NoneType,

        pub const c_name = "struct B_NoneTypeG_class";
        pub const c_fields = .{ .class = "" };
    };

    var methods: Methods = .{
        .class = .{ .name = "B_NoneType", .descriptor = common.descriptor(NoneType), .superclass = &c.B_valueG_methods },
        .__init__ = &defaultInit,
        .__serialize__ = &__serialize__,
        .__deserialize__ = &__deserialize__,
    };

    fn new() callconv(.c) *NoneType {
        return common.cleared(NoneType, comptime common.kindOf(NoneType), &methods);
    }

    // A header row and no fields
    fn __serialize__(_: ?*NoneType, state: *State) callconv(.c) void {
        _ = c.@"$add_header"(serial_id, 0, state);
    }

    fn __deserialize__(_: ?*NoneType, state: *State) callconv(.c) ?*NoneType {
        _ = state.takeRow();
        return null;
    }
};

// What this file uses of C
pub const c = struct {
    pub extern var B_valueG_methods: Class;

    pub extern fn @"$add_header"(class_id: c_int, blob_size: i64, state: *State) *common.Row;
};

const none_text = common.staticStr("None");

// B_None_str: the str of None, which nothing writes. The cast is for C, where
// a B_str points to a struct that is not const.
pub const str: *Str = @constCast(&none_text);

// $default__init__: the __init__ of a class whose objects need none
fn defaultInit(_: Word) callconv(.c) void {}

pub const c_exports = .{
    .{ "B_NoneTypeG_methods", &NoneType.methods },
    .{ "B_NoneTypeG_new", &NoneType.new },
    .{ "B_None_str", &str },
    .{ "$default__init__", &defaultInit },
};

comptime {
    common.exportAll(@This());
}
