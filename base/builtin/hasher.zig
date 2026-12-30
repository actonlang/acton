// The hasher class of __builtin__.act, a Wyhash with a seed that takes bytes
// in pieces, and B_hash, the hash of a value by its Hashable witness, which
// dict and set take of their keys.
//
// hasher.h is what C sees, with the class struct and the methods that the
// generated __builtin__.h declares. ../c_checks.zig checks them against this
// file.

const std = @import("std");
const common = @import("common.zig");
const int = @import("int.zig");
const Float = @import("float.zig").Float;
const Complex = @import("complex.zig").Complex;
const Bool = @import("bool.zig").Bool;
const witnesses = @import("staticWitnesses.zig");

const Wyhash = std.hash.Wyhash;
const Word = common.Word;
const Class = common.Class;
const Str = common.Str;
const State = common.State;
const NoneType = common.Opaque("struct B_NoneType");
const Bytes = common.Bytes;
const Chunks = common.Chunks;

// struct B_Hashable, a Hashable witness, with all the methods of its class:
// common.Hashable leaves out those that only hashing calls
pub const Hashable = extern struct {
    class: *const HashableClass,

    pub const c_name = "struct B_Hashable";

    pub inline fn hash(w: *Hashable, x: Word, h: *Hasher) void {
        _ = w.class.hash(w, x, h);
    }
};

pub const HashableClass = extern struct {
    class: Class,
    __init__: ?*const anyopaque,
    __serialize__: ?*const anyopaque,
    __deserialize__: ?*const anyopaque,
    __eq__: *const fn (*Hashable, Word, Word) callconv(.c) bool,
    __ne__: *const fn (*Hashable, Word, Word) callconv(.c) bool,
    hash: *const fn (*Hashable, Word, *Hasher) callconv(.c) ?*NoneType,

    pub const c_name = "struct B_HashableG_class";
    pub const c_fields = .{ .class = "" };
};

// What this file uses of C
pub const c = struct {
    pub extern var B_hasherG_methods: Class;
    pub extern fn actStrChunks(it: *Chunks, s: *Str) void;
    pub extern fn actBytesChunks(it: *Chunks, b: *Bytes) void;
    pub extern fn actChunkNext(it: *Chunks, p: *[*]const u8, n: *i64) bool;
};

// struct B_hasher
pub const Hasher = extern struct {
    class: *Class = &c.B_hasherG_methods,
    wyhash: *Wyhash,

    pub const c_name = "struct B_hasher";
    pub const c_fields = .{ .wyhash = "_hasher" };

    fn new(seed: u64) callconv(.c) *Hasher {
        const self: *Hasher = @ptrCast(@alignCast(common.make(comptime common.kindOf(Hasher), &c.B_hasherG_methods, @sizeOf(Hasher))));
        _ = self.__init__(seed);
        return self;
    }

    // The state comes from the collector, without pointers, since the hasher
    // may outlive the function that made it
    pub fn __init__(self: *Hasher, seed: u64) callconv(.c) ?*NoneType {
        const state = &common.pointerFree(Wyhash, 1)[0];
        state.* = Wyhash.init(seed);
        self.wyhash = state;
        return null;
    }

    pub fn update(self: *Hasher, data: *Bytes) callconv(.c) ?*NoneType {
        var it: Chunks = undefined;
        c.actBytesChunks(&it, data);
        updateLeaves(self.wyhash, &it);
        return null;
    }

    pub fn finalize(self: *Hasher) callconv(.c) u64 {
        return self.wyhash.final();
    }

    pub fn __serialize__(_: *Hasher, _: *State) callconv(.c) void {}

    pub fn __deserialize__(_: ?*Hasher, _: *State) callconv(.c) *Hasher {
        return new(0);
    }

    // What generated code calls for a hasher without a witness

    fn @"bool"(_: *Hasher) callconv(.c) bool {
        return true;
    }

    fn text(self: *Hasher) callconv(.c) *Str {
        return common.c.@"$FORMAT"("<hasher object at %p>", self);
    }
};

const ShowD_hasher = opaque {
    pub const c_name = "struct B_ShowD_hasher";

    pub fn __str__(_: *ShowD_hasher, self: *Hasher) callconv(.c) *Str {
        return self.text();
    }

    pub fn __repr__(_: *ShowD_hasher, self: *Hasher) callconv(.c) *Str {
        return self.text();
    }
};

const BoolD_hasher = opaque {
    pub const c_name = "struct B_BoolD_hasher";

    pub fn __bool__(_: *BoolD_hasher, self: *Hasher) callconv(.c) bool {
        return self.bool();
    }
};

// The Wyhash of the leaves of a value, a str or a bytes, one at a time
fn updateLeaves(h: *Wyhash, it: *Chunks) void {
    var p: [*]const u8 = undefined;
    var n: i64 = undefined;
    while (c.actChunkNext(it, &p, &n)) h.update(p[0..@intCast(n)]);
}

// B_hash //////////////////////////////////////////////////////////////////////

// The Wyhash, seed 0, of the leaves of a value, a str or a bytes, the same as
// of all its bytes in one run. Out of line, so that the cursor is not in the
// frame of B_hash during the call of a witness there, which may allocate.
noinline fn hashLeaves(value: *anyopaque, is_bytes: bool) u64 {
    var it: Chunks = undefined;
    if (is_bytes)
        c.actBytesChunks(&it, @ptrCast(@alignCast(value)))
    else
        c.actStrChunks(&it, @ptrCast(@alignCast(value)));
    var h = Wyhash.init(0);
    updateLeaves(&h, &it);
    return h.final();
}

// The Wyhash, seed 0, of the bytes of x, which are known at compile time
inline fn hashBytesOf(x: anytype) u64 {
    return @call(.always_inline, Wyhash.hash, .{ 0, std.mem.asBytes(x) });
}

// Whether w is the witness object x
inline fn is(w: *const anyopaque, x: *const anyopaque) bool {
    return w == x;
}

// The value of a box of an int type T
inline fn intOf(comptime T: type, value: *anyopaque) T {
    return int.value(T, value);
}

// The hash of value by its witness wit. The builtin types each hash one
// buffer, which takes no hasher, so the keys of dict and set allocate none
// for them. Any other witness hashes into a hasher on the stack: the hasher
// argument of Hashable.hash does not escape, as the compiler checks.
fn hash(wit: *Hashable, value: Word) callconv(.c) u64 {
    const w: *const anyopaque = wit;
    const v = value.?;
    if (is(w, &witnesses.B_HashableD_intG_instance)) return hashBytesOf(&intOf(i64, v));
    if (is(w, &witnesses.B_HashableD_u64G_instance)) return hashBytesOf(&intOf(u64, v));
    if (is(w, &witnesses.B_HashableD_strG_instance)) {
        const s: *Str = @ptrCast(@alignCast(v));
        if (s.bytes) |bytes| return Wyhash.hash(0, bytes[0..@intCast(s.nbytes)]);
        return hashLeaves(v, false);
    }
    if (is(w, &witnesses.B_HashableD_bytesG_instance)) {
        const b: *Bytes = @ptrCast(@alignCast(v));
        if (b.bytes) |bytes| return Wyhash.hash(0, bytes[0..@intCast(b.nbytes)]);
        return hashLeaves(v, true);
    }
    if (is(w, &witnesses.B_HashableD_floatG_instance)) {
        const x = @as(*Float, @ptrCast(@alignCast(v))).val;
        // Equal positive and negative zero hash the same
        return hashBytesOf(&@as(f64, if (x == 0.0) 0.0 else x));
    }
    if (is(w, &witnesses.B_HashableD_complexG_instance)) {
        return hashBytesOf(&@as(*Complex, @ptrCast(@alignCast(v))).val.hashParts());
    }
    if (is(w, &witnesses.B_HashableD_boolG_instance)) return hashBytesOf(&@as(*Bool, @ptrCast(@alignCast(v))).val);
    if (is(w, &witnesses.B_HashableD_i32G_instance)) return hashBytesOf(&intOf(i32, v));
    if (is(w, &witnesses.B_HashableD_i16G_instance)) return hashBytesOf(&intOf(i16, v));
    if (is(w, &witnesses.B_HashableD_i8G_instance)) return hashBytesOf(&intOf(i8, v));
    if (is(w, &witnesses.B_HashableD_u32G_instance)) return hashBytesOf(&intOf(u32, v));
    if (is(w, &witnesses.B_HashableD_u16G_instance)) return hashBytesOf(&intOf(u16, v));
    if (is(w, &witnesses.B_HashableD_u8G_instance)) return hashBytesOf(&intOf(u8, v));
    // A u1 lies in a byte of its box
    if (is(w, &witnesses.B_HashableD_u1G_instance)) return hashBytesOf(&@as(u8, intOf(u1, v)));

    var state = Wyhash.init(0);
    var h: Hasher = .{ .wyhash = &state };
    wit.hash(value, &h);
    return state.final();
}

// What this file exports
pub const c_exports = .{
    .{ "B_hasherG_new", &Hasher.new },
    .{ "B_hasherD_", Hasher },
    .{ "B_hasher_bool", &Hasher.bool },
    .{ "B_hasher_str", &Hasher.text },
    .{ "B_hasher_repr", &Hasher.text },
    .{ "B_ShowD_hasherD_", ShowD_hasher },
    .{ "B_BoolD_hasherD_", BoolD_hasher },
    .{ "B_hash", &hash },
};

comptime {
    common.exportAll(@This());
}
