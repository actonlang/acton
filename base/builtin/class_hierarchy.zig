// The roots of the class hierarchy: $Serializable, how value and object show
// and test true, and the classes and allocation of the tables that C code
// keeps the entries of a hash table in.
//
// class_hierarchy.h is what C sees: the structs that every class struct and
// table class starts with, $Serializable, the macros that define Show and
// Bool witnesses by native functions, and the declarations of what this file
// exports. ../c_checks.zig checks them against the Zig code.
//
// A raise longjmps out of the Zig frames that called it. Zig knows nothing of
// that, so no defer or errdefer may wait in a function that can raise.

const std = @import("std");
const common = @import("common.zig");
const none = @import("none.zig");

const Class = common.Class;
const Str = common.Str;
const State = common.State;
const NoneType = common.Opaque("struct B_NoneType");

// struct $Serializable in class_hierarchy.h
pub const Serializable = extern struct {
    class: *const SerializableClass,

    pub const c_name = "struct $Serializable";

    var methods: SerializableClass = .{
        .class = .{ .name = "$Serializable", .descriptor = common.descriptor(Serializable) },
        .__init__ = __init__,
        .__serialize__ = null,
        .__deserialize__ = null,
    };

    fn __init__(_: *Serializable) callconv(.c) ?*NoneType {
        return null;
    }
};

pub const SerializableClass = extern struct {
    class: Class,
    __init__: *const fn (*Serializable) callconv(.c) ?*NoneType,
    __serialize__: ?*const fn (*Serializable, *State) callconv(.c) void,
    // self is null but in the restore of an actor, and the result null for
    // None
    __deserialize__: ?*const fn (?*Serializable, ?*State) callconv(.c) ?*Serializable,

    pub const c_name = "struct $SerializableG_class";
    pub const c_fields = .{ .class = "" };
};

// struct B_value in the generated __builtin__.h. None, a null, is a value too.
pub const Value = extern struct {
    class: *const Class,

    pub const c_name = "struct B_value";

    pub fn __str__(self: ?*Value) callconv(.c) *Str {
        const v = self orelse return none.str;
        return text(v.class, v);
    }

    pub fn __repr__(self: ?*Value) callconv(.c) *Str {
        return __str__(self);
    }

    pub fn __bool__(self: ?*Value) callconv(.c) bool {
        return self != null;
    }
};

// struct B_object in the generated __builtin__.h
const Object = extern struct {
    class: *const Class,

    pub const c_name = "struct B_object";

    pub fn __str__(self: *Object) callconv(.c) *Str {
        return text(self.class, self);
    }

    pub fn __bool__(_: *Object) callconv(.c) bool {
        return true;
    }
};

// The Show and Bool witnesses of value and object, whose protocols take the
// native functions as their defaults

const ShowD_value = opaque {
    pub const c_name = "struct B_ShowD_value";

    pub fn __str__(_: ?*ShowD_value, self: ?*Value) callconv(.c) *Str {
        return Value.__str__(self);
    }

    pub fn __repr__(_: ?*ShowD_value, self: ?*Value) callconv(.c) *Str {
        return Value.__repr__(self);
    }
};

const BoolD_value = opaque {
    pub const c_name = "struct B_BoolD_value";

    pub fn __bool__(_: ?*BoolD_value, self: ?*Value) callconv(.c) bool {
        return Value.__bool__(self);
    }
};

const ShowD_object = opaque {
    pub const c_name = "struct B_ShowD_object";

    pub fn __str__(_: ?*ShowD_object, self: *Object) callconv(.c) *Str {
        return self.__str__();
    }

    pub fn __repr__(_: ?*ShowD_object, self: *Object) callconv(.c) *Str {
        return Value.__repr__(@ptrCast(self));
    }
};

const BoolD_object = opaque {
    pub const c_name = "struct B_BoolD_object";

    pub fn __bool__(_: ?*BoolD_object, self: *Object) callconv(.c) bool {
        return self.__bool__();
    }
};

// struct $TableG_class in class_hierarchy.h
const TableClass = extern struct {
    name: [*:0]const u8,
    descriptor: usize,
    // The number of buckets of a table of the class
    size: u64,

    pub const c_name = "struct $TableG_class";
    pub const c_fields = .{ .name = "$name", .descriptor = "$GCdescr" };

    // Fills classes, the classes of the tables of 2^i buckets, with name and
    // the descriptor of scan
    fn initAll(classes: [*]TableClass, name: [*:0]u8, scan: MarkProc) callconv(.c) void {
        const descriptor = c.acton_gc_scan_descriptor(scan);
        for (classes[0..64], 0..) |*class, i| class.* = .{ .name = name, .descriptor = descriptor, .size = @as(u64, 1) << @intCast(i) };
    }

    // A table of size bytes of class, cleared but for its first word, class.
    // It is an object of the class kind, like those of acton_new, but it can
    // be too large for the memory there is, which raises MemoryError.
    fn newTable(size: usize, class: *TableClass) callconv(.c) *anyopaque {
        return common.make(.class, class, size);
    }
};

const MsEntry = common.Opaque("struct GC_ms_entry");

// GC_mark_proc in gc/gc_mark.h, where the words are GC_word
const MarkProc = *const fn ([*]usize, *MsEntry, *MsEntry, usize) callconv(.c) *MsEntry;

// What this file uses of C
pub const c = struct {
    pub extern fn actStrFromCStringCopy(s: [*:0]const u8) *Str;
    pub extern fn acton_gc_scan_descriptor(scan: MarkProc) usize;
};

// unmangle_name: the name of a class as Acton writes it, without the prefix
// B_ and with a dot for each Q_ of a nested module, in a new string
fn unmangleName(input: ?[*:0]u8) callconv(.c) ?[*:0]u8 {
    const in = std.mem.span(input orelse return null);
    const src = if (std.mem.startsWith(u8, in, "B_")) in[2..] else in;
    const out = common.pointerFree(u8, in.len + 1);
    var n: usize = 0;
    var i: usize = 0;
    while (i < src.len) : (n += 1) {
        if (src[i] == 'Q' and i + 1 < src.len and src[i + 1] == '_') {
            out[n] = '.';
            i += 2;
        } else {
            out[n] = src[i];
            i += 1;
        }
    }
    out[n] = 0;
    return out[0..n :0].ptr;
}

// The name of class as Acton writes it
pub fn nameOf(class: *const Class) *Str {
    return c.actStrFromCStringCopy(unmangleName(@constCast(class.name)).?);
}

// <name object at address>, the name without the prefix B_
pub fn text(class: *const Class, self: *const anyopaque) *Str {
    return common.c.@"$FORMAT"("<%s object at %p>", unmangleName(@constCast(class.name)), self);
}

// What this file exports
pub const c_exports = .{
    .{ "unmangle_name", &unmangleName },
    .{ "$SerializableG_methods", &Serializable.methods },
    .{ "$TableG_init_classes", &TableClass.initAll },
    .{ "$TableG_new", &TableClass.newTable },
    .{ "B_valueD_", Value },
    .{ "B_objectD_", Object },
    .{ "B_ShowD_valueD_", ShowD_value },
    .{ "B_BoolD_valueD_", BoolD_value },
    .{ "B_ShowD_objectD_", ShowD_object },
    .{ "B_BoolD_objectD_", BoolD_object },
};

comptime {
    common.exportAll(@This());
}
