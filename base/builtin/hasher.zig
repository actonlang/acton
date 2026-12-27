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
const float = @import("float.zig");
const complex = @import("complex.zig");
const boolean = @import("bool.zig");
const witnesses = @import("staticWitnesses.zig");

const Wyhash = std.hash.Wyhash;
const Word = common.Word;
const Class = common.Class;
const Str = common.Str;
const Hasher = common.Hasher;
const State = common.State;
const NoneType = common.Opaque("struct B_NoneType");
const ShowWitness = common.Opaque("struct B_ShowD_hasher");
const BoolWitness = common.Opaque("struct B_BoolD_hasher");

// The start of struct B_bytes in str.h
const Bytes = extern struct {
    class: *const anyopaque,
    nbytes: i64,
    // null in a node, whose bytes lie in its leaves
    bytes: ?[*]const u8,

    pub const c_start = "struct B_bytes";
};

// act_chunks in str.h, the cursor over the leaves of a str or a bytes, which
// lives on the stack of the walk. Zig only holds it, for the functions of
// str.c.
const Chunks = extern struct {
    words: [120]u64,

    pub const c_type = "act_chunks";
};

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

// The hasher class ////////////////////////////////////////////////////////////

// The state of a hasher comes from the collector, without pointers, since
// the hasher may outlive the function that made it
fn init(self: *Hasher, seed: u64) callconv(.c) ?*NoneType {
    const state = &common.pointerFree(Wyhash, 1)[0];
    state.* = Wyhash.init(seed);
    self.wyhash = state;
    return null;
}

// The Wyhash of the leaves of a value, a str or a bytes, one at a time
fn updateLeaves(h: *Wyhash, it: *Chunks) void {
    var p: [*]const u8 = undefined;
    var n: i64 = undefined;
    while (c.actChunkNext(it, &p, &n)) h.update(p[0..@intCast(n)]);
}

fn update(self: *Hasher, data: *Bytes) callconv(.c) ?*NoneType {
    var it: Chunks = undefined;
    c.actBytesChunks(&it, data);
    updateLeaves(self.wyhash, &it);
    return null;
}

fn finalize(self: *Hasher) callconv(.c) u64 {
    return self.wyhash.final();
}

fn new(seed: u64) callconv(.c) *Hasher {
    const self: *Hasher = @ptrCast(@alignCast(common.make(comptime common.kindOf(Hasher), &c.B_hasherG_methods, @sizeOf(Hasher))));
    _ = init(self, seed);
    return self;
}

fn serializeHasher(_: *Hasher, _: *State) callconv(.c) void {}

fn deserializeHasher(_: ?*Hasher, _: *State) callconv(.c) *Hasher {
    return new(0);
}

fn isTrue(_: *Hasher) callconv(.c) bool {
    return true;
}

fn text(self: *Hasher) callconv(.c) *Str {
    return common.c.@"$FORMAT"("<hasher object at %p>", self);
}

fn showStr(_: *ShowWitness, self: *Hasher) callconv(.c) *Str {
    return text(self);
}

fn boolBool(_: *BoolWitness, self: *Hasher) callconv(.c) bool {
    return isTrue(self);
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
        const x = @as(*float.Float, @ptrCast(@alignCast(v))).val;
        // Equal positive and negative zero hash the same
        return hashBytesOf(&@as(f64, if (x == 0.0) 0.0 else x));
    }
    if (is(w, &witnesses.B_HashableD_complexG_instance)) {
        return hashBytesOf(&complex.hashParts(@as(*complex.Complex, @ptrCast(@alignCast(v))).val));
    }
    if (is(w, &witnesses.B_HashableD_boolG_instance)) return hashBytesOf(&@as(*boolean.Bool, @ptrCast(@alignCast(v))).val);
    if (is(w, &witnesses.B_HashableD_i32G_instance)) return hashBytesOf(&intOf(i32, v));
    if (is(w, &witnesses.B_HashableD_i16G_instance)) return hashBytesOf(&intOf(i16, v));
    if (is(w, &witnesses.B_HashableD_i8G_instance)) return hashBytesOf(&intOf(i8, v));
    if (is(w, &witnesses.B_HashableD_u32G_instance)) return hashBytesOf(&intOf(u32, v));
    if (is(w, &witnesses.B_HashableD_u16G_instance)) return hashBytesOf(&intOf(u16, v));
    if (is(w, &witnesses.B_HashableD_u8G_instance)) return hashBytesOf(&intOf(u8, v));
    // A u1 lies in a byte of its box
    if (is(w, &witnesses.B_HashableD_u1G_instance)) return hashBytesOf(&@as(u8, intOf(u1, v)));

    var state = Wyhash.init(0);
    var h: Hasher = .{ .class = &c.B_hasherG_methods, .wyhash = &state };
    wit.hash(value, &h);
    return state.final();
}

// What this file exports
pub const c_exports = .{
    .{ "B_hasherD___init__", &init },
    .{ "B_hasherD_update", &update },
    .{ "B_hasherD_finalize", &finalize },
    .{ "B_hasherD___serialize__", &serializeHasher },
    .{ "B_hasherD___deserialize__", &deserializeHasher },
    .{ "B_hasherG_new", &new },
    .{ "B_hasher_bool", &isTrue },
    .{ "B_hasher_str", &text },
    .{ "B_hasher_repr", &text },
    .{ "B_ShowD_hasherD___str__", &showStr },
    .{ "B_ShowD_hasherD___repr__", &showStr },
    .{ "B_BoolD_hasherD___bool__", &boolBool },
    .{ "B_hash", &hash },
};

comptime {
    common.exportAll(c_exports);
}
