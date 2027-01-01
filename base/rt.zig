// What generated Zig uses of the runtime: the types that it names, the
// functions that the compiler inlines into it, and the runtime's functions,
// which it calls by their C names (the namespace c). CodeGenZig.hs in the
// compiler writes the uses. A C name $x is x here.
//
// Every generated module is compiled apart from base. A type, a constant or
// an inline function of this file is compiled into the module that uses it.
// A function or variable of base has one copy, which the module reaches by
// its symbol: a class is the address of its methods table, so a second copy
// would be another class.
//
// c_checks.zig checks what this file shares with C.

const std = @import("std");
const common = @import("builtin/common.zig");
const array = @import("builtin/array.zig");
const bitarray = @import("builtin/bitarray.zig");
const bitset = @import("builtin/bitset.zig");
const cell = @import("builtin/cell.zig");
const dict = @import("builtin/dict.zig");
const function = @import("builtin/function.zig");
const idict = @import("builtin/idict.zig");
const ilist = @import("builtin/ilist.zig");
const iset = @import("builtin/iset.zig");
const reduce = @import("builtin/reduce.zig");
const serialize = @import("builtin/serialize.zig");
const set = @import("builtin/set.zig");
const str_types = @import("builtin/str.zig");
const wbar = @import("rts/wbar.zig");
const FormatArg = @import("builtin/str_format.zig").Arg;

const rt = @This();

pub const Word = common.Word;
pub const Class = common.Class;
pub const State = common.State;
pub const Kind = common.Kind;

// Objects /////////////////////////////////////////////////////////////////////

// The pointer words of instance struct T after its class: bit i % 64 of
// element i / 64 for word i, as GC_set_bit sets them. For a T of more words
// than a bitmap descriptor names, which common.zig leaves out.
fn pointerMap(comptime T: type) [(@sizeOf(T) / 8 + 63) / 64]u64 {
    @setEvalBranchQuota(1_000_000);
    const empty: [(@sizeOf(T) / 8 + 63) / 64]u64 = @splat(0);
    return marked(T, 0, empty);
}

fn marked(comptime T: type, comptime word: usize, comptime map: anytype) @TypeOf(map) {
    var m = map;
    switch (@typeInfo(T)) {
        .pointer => m[word / 64] |= @as(u64, 1) << (word % 64),
        .optional => |o| m = marked(o.child, word, m),
        .array => |a| for (0..a.len) |i| {
            m = marked(a.child, word + i * @sizeOf(a.child) / 8, m);
        },
        .@"struct" => |info| for (info.field_names, info.field_types) |name, F| {
            if (!std.mem.eql(u8, name, "class")) m = marked(F, word + @offsetOf(T, name) / 8, m);
        },
        else => {},
    }
    return m;
}

// The kind of the collector for the objects of instance struct T, as
// ACTON_GC_KIND gives it in C (rts/common.h)
pub fn kindOf(comptime T: type) Kind {
    @setEvalBranchQuota(100_000);
    if (@sizeOf(T) <= 8 * common.descriptor_words) return common.kindOf(T);
    const n = comptime blk: {
        var count = 0;
        for (pointerMap(T)) |w| count += @popCount(w);
        break :blk count;
    };
    return if (n == 0) .pointer_free else if (n == @sizeOf(T) / 8 - 1) .normal else .class;
}

// The descriptor of the objects of instance struct T, which its class struct
// holds (ACTON_GC_DESCRIBE)
pub fn descriptor(comptime T: type) usize {
    @setEvalBranchQuota(100_000);
    if (@sizeOf(T) <= 8 * common.descriptor_words) return comptime common.descriptor(T);
    const map = comptime pointerMap(T);
    return c.acton_gc_descriptor(&map, @sizeOf(T) / 8);
}

// A new object of instance struct T whose methods table is methods (acton_new)
pub inline fn new(comptime T: type, methods: anytype) *T {
    return @ptrCast(@alignCast(common.make(comptime kindOf(T), methods, @sizeOf(T))));
}

// A new actor of instance struct T ($NEWACTOR)
pub inline fn newActor(comptime T: type, methods: anytype) *T {
    return @ptrCast(@alignCast(c.@"$newactor"(@sizeOf(T), @ptrCast(@constCast(methods)), comptime @backingInt(kindOf(T))).?));
}

// slot.* = value with the write barrier (rts/wbar.zig), for a pointer in a
// heap object
pub inline fn store(slot: anytype, value: @TypeOf(slot.*)) void {
    wbar.store(slot, value);
}

// Checks that Own, the struct that the .ext.zig of a module has for a class,
// starts with the fields that the attributes of the class in Acton give, by
// their names, which c_fields has for a field with another one. The witnesses
// (W_) are the compiler's, and any name will do. The fields after them are the
// module's own.
pub fn startsLayout(comptime Class_: type, comptime Own: type) void {
    const a = @typeInfo(Class_).@"struct".field_names;
    const b = @typeInfo(Own).@"struct".field_names;
    const starts = a.len <= b.len and for (a, b[0..a.len]) |x, y| {
        const attribute = if (@hasDecl(Own, "c_fields") and @hasField(@TypeOf(Own.c_fields), y)) @field(Own.c_fields, y) else y;
        if (!std.mem.startsWith(u8, x, "W_") and !std.mem.eql(u8, x, attribute)) break false;
        if (@offsetOf(Class_, x) != @offsetOf(Own, y) or @sizeOf(@FieldType(Class_, x)) != @sizeOf(@FieldType(Own, y))) break false;
    } else true;
    if (!starts) @compileError(@typeName(Own) ++ " does not start with the attributes of its class in Acton");
}

// The same for a class whose objects the generated code lays out, as its
// __init__ is in Acton: the struct has no other fields
pub fn sameLayout(comptime Class_: type, comptime Own: type) void {
    startsLayout(Class_, Own);
    if (@typeInfo(Class_).@"struct".field_names.len != @typeInfo(Own).@"struct".field_names.len)
        @compileError(@typeName(Own) ++ " has fields that its class in Acton lacks: only a class whose __init__ is NotImplemented can have them");
}

// Calls f, a function of the module's own Zig (its .ext.zig), which may know
// a reference by another type than the generated code
pub inline fn call(comptime Result: type, comptime f: anytype, args: anytype) Result {
    const Own = std.meta.ArgsTuple(@TypeOf(f));
    if (comptime @as(Own, undefined).len != args.len) @compileError("the Zig function takes another number of arguments than its Acton declaration");
    var own: Own = undefined;
    inline for (args, 0..) |arg, i| own[i] = as(@TypeOf(own[i]), arg);
    return as(Result, @call(.auto, f, own));
}

inline fn as(comptime T: type, x: anytype) T {
    if (@TypeOf(x) == T) return x;
    if (comptime !(isReference(T) and isReference(@TypeOf(x))))
        @compileError("the Zig function has " ++ @typeName(T) ++ " where its Acton declaration has " ++ @typeName(@TypeOf(x)));
    const ref: ?*anyopaque = @ptrCast(@constCast(x));
    return if (@typeInfo(T) == .optional) @ptrCast(@alignCast(ref)) else @ptrCast(@alignCast(ref.?));
}

fn isReference(comptime T: type) bool {
    return switch (@typeInfo(T)) {
        .optional => |o| @typeInfo(o.child) == .pointer,
        .pointer => |p| p.size == .one,
        else => false,
    };
}

// obj as an object of T, before an explicit call of the __init__ of T, which
// stores into it without barriers: marks every block that holds the T
pub inline fn wbarObject(comptime T: type, obj: anytype) ?*T {
    wbar.range(@ptrCast(obj.?), @sizeOf(T));
    return @ptrCast(@alignCast(obj));
}

// The type of field name of instance struct S, which a subclass repeats in
// its own: Absent when S has no such field, as a class with a method written
// in C, which declares no presence bits
pub fn FieldOr(comptime S: type, comptime name: []const u8, comptime Absent: type) type {
    return if (@typeInfo(S) == .@"struct" and @hasField(S, name)) @FieldType(S, name) else Absent;
}

// The methods table of obj, whose class struct is Table
pub inline fn classOf(comptime Table: type, obj: anytype) *const Table {
    return @as(*const *const Table, @ptrCast(@alignCast(obj))).*;
}

pub inline fn isinstance(x: anytype, methods: anytype) bool {
    const obj: *const Object = @ptrCast(@alignCast(x orelse return false));
    const class: *const Class = @ptrCast(methods);
    var k: ?*const Class = obj.class;
    while (k) |this| : (k = this.superclass) if (this == class) return true;
    return false;
}

const Object = extern struct {
    class: *const Class,
};

const Value = common.Opaque("struct B_value");

// The builtin types whose objects are not written in Acton ////////////////////

// The instance structs, by the names of the classes in __builtin__.act, for
// this file and for the .ext.zig of a module. Generated code knows the objects
// by the types that the compiler declares for them (B), which hold the
// functions of base for each type. Those of the scalar types also have
// - Raw: the type of the value
// - id: the class id of their boxes (registration.h)
// - box: a value as an object
pub const native = struct {
    pub const Actor = ActorHeader;
    pub const Msg = common.Msg;

    pub const int = Scalar("int", i64, I64_ID);
    pub const @"i32" = Scalar("i32", i32, I32_ID);
    pub const @"i16" = Scalar("i16", i16, I16_ID);
    pub const @"i8" = Scalar("i8", i8, I8_ID);
    pub const @"u64" = Scalar("u64", u64, U64_ID);
    pub const @"u32" = Scalar("u32", u32, U32_ID);
    pub const @"u16" = Scalar("u16", u16, U16_ID);
    pub const @"u8" = Scalar("u8", u8, U8_ID);
    pub const @"u1" = Scalar("u1", u8, U1_ID);
    pub const float = Scalar("float", f64, FLOAT_ID);
    pub const @"bool" = Scalar("bool", bool, BOOL_ID);
    pub const cptr = Scalar("cptr", ?*anyopaque, CPTR_ID);
    pub const bigint = common.Opaque("struct B_bigint");
    pub const complex = common.Opaque("struct B_complex");

    pub const str = common.Str;
    pub const bytes = Bytes;
    pub const bytearray = common.Opaque("struct B_bytearray");
    pub const slice = Slice;
    pub const range = Range;
    pub const hasher = common.Hasher;

    pub const list = common.List;
    pub const ilist = ilist_zig.Ilist;
    pub const dict = dict_zig.Dict;
    pub const idict = idict_zig.Idict;
    pub const flatdict = Flatdict;
    pub const set = set_zig.Set;
    pub const iset = iset_zig.Iset;
    pub const array = array_zig.Array;
    pub const bitarray = bitarray_zig.Bitarray;
    pub const bitset = bitset_zig.Bitset;
};

const B = @import("acton_decls").@"__builtin__";

// How the declared type Box of a scalar makes an object of a value
pub fn Boxing(comptime Box: type) type {
    const Own = @field(native, Box.type_name);
    return struct {
        pub inline fn box(x: Box.Raw) (if (Box.Raw == ?*anyopaque) ?*Box else *Box) {
            return @ptrCast(Own.box(x));
        }
    };
}

const array_zig = array;
const bitarray_zig = bitarray;
const bitset_zig = bitset;
const dict_zig = dict;
const idict_zig = idict;
const ilist_zig = ilist;
const iset_zig = iset;
const set_zig = set;

pub const tuple = common.Tuple;

pub const NoneType = common.Opaque("struct B_NoneType");

// struct B_<name> in int.h, float.h, bool.h and cptr.h
fn Scalar(comptime name: [:0]const u8, comptime T: type, comptime class_id: c_int) type {
    return extern struct {
        class: *Class,
        val: T,

        const Self = @This();
        const methods = @extern(*Class, .{ .name = "B_" ++ name ++ "G_methods" });

        pub const c_name = "struct B_" ++ name;
        pub const type_name = name;
        pub const Raw = T;
        pub const id = class_id;

        // toB_<name>: the ints from small_min to small_max and the bools
        // share static boxes, and a null cptr is None
        pub inline fn box(x: T) (if (T == ?*anyopaque) ?*Self else *Self) {
            if (T == i64) {
                const i = @as(u64, @bitCast(x)) -% @as(u64, @bitCast(small_min));
                if (i < small_count) return @constCast(&c.B_int_small[i]);
            } else if (T == bool) {
                return if (x) c.B_True else c.B_False;
            } else if (T == ?*anyopaque) {
                return @ptrCast(@alignCast(c.toB_cptr(x)));
            }
            // Pointer-free memory. common.make would count its compile-time
            // calls against the branch quota of every function that boxes.
            const p: *Self = @ptrCast(@alignCast(common.c.acton__allocator.malloc_atomic(@sizeOf(Self)) orelse common.raiseNoMemory()));
            p.* = .{ .class = methods, .val = x };
            return p;
        }
    };
}

// The shape of the closures of a family with some number of references, such
// as "$Cont_R1": base's, by which C code tells the families apart
pub inline fn shape(comptime payload: []const u8) *const function.ClosureShape {
    return @extern(*const function.ClosureShape, .{ .name = payload ++ "_shape" });
}

// The value in x, a box of Box
pub inline fn unbox(comptime Box: type, x: anytype) Box.Raw {
    const p: ?*const Box = @ptrCast(@alignCast(x));
    if (Box.Raw == ?*anyopaque) return if (p) |b| b.val else null;
    return p.?.val;
}

// The bounds of B_int_small in int.h
const small_min: i64 = -5;
const small_count = 262;

// The class ids of the types that a field holds raw, and that of a field that
// holds a reference in the layout of a closure
pub const CLOSURE_REF = serialize.closure_ref;
pub const FLOAT_ID = 3;
pub const BOOL_ID = 5;
pub const I8_ID = 54;
pub const I16_ID = 55;
pub const I32_ID = 56;
pub const I64_ID = 57;
pub const U1_ID = 58;
pub const U8_ID = 59;
pub const U16_ID = 60;
pub const U32_ID = 61;
pub const U64_ID = 62;
pub const CPTR_ID = 85;

pub const c_values = .{
    .{ "FLOAT_ID", FLOAT_ID },
    .{ "BOOL_ID", BOOL_ID },
    .{ "I8_ID", I8_ID },
    .{ "I16_ID", I16_ID },
    .{ "I32_ID", I32_ID },
    .{ "I64_ID", I64_ID },
    .{ "U1_ID", U1_ID },
    .{ "U8_ID", U8_ID },
    .{ "U16_ID", U16_ID },
    .{ "U32_ID", U32_ID },
    .{ "U64_ID", U64_ID },
    .{ "CPTR_ID", CPTR_ID },
};

const Bytes = common.Bytes;
const Flatdict = @import("builtin/flatdict.zig").Flatdict;
// Generated code has these two in the frame too, for a loop over a range and
// for a function that slices
pub const Range = @import("builtin/range.zig").Range;
pub const Slice = @import("builtin/slice.zig").Slice;

// struct B_Actor in rts.h, the header that every actor starts with
const ActorHeader = extern struct {
    class: *Class,
    @"$next": ?*ActorHeader,
    B_Msg: ?*native.Msg,
    B_Msg_tail: ?*native.Msg,
    B_Msg_lock: Lock,
    @"$affinity": i64,
    @"$outgoing": ?*native.Msg,
    @"$newborns": ?*common.List,
    @"$waitsfor": ?*native.Msg,
    @"$consume_hd": i64,
    @"$catcher": ?*Catcher,
    @"$globkey": i64,

    pub const c_name = "struct B_Actor";
};

// $Lock in builtin.h. Only the RTS reads and writes it, atomically.
pub const Lock = u8;
pub const Catcher = common.Opaque("struct $Catcher");

// A FixedArray[8, float] outside an object
pub const vec8 = @Vector(8, f64);

pub inline fn fixedarray8_index(x: vec8, index: i64) f64 {
    if (index < 0 or index >= 8) c.B_array_index_error(index);
    const values: [8]f64 = x;
    return values[@intCast(index)];
}

pub inline fn fixedarray8_make(a0: f64, a1: f64, a2: f64, a3: f64, a4: f64, a5: f64, a6: f64, a7: f64) vec8 {
    return .{ a0, a1, a2, a3, a4, a5, a6, a7 };
}

// Literals ////////////////////////////////////////////////////////////////////

// The str s, whose characters are all ASCII, one constant in the program. The
// empty str and those of one character are the shared ones of base.
pub inline fn str(comptime s: []const u8) *B.str {
    return comptime switch (s.len) {
        0 => @ptrCast(&c.null_struct),
        1 => @ptrCast(&c.ascii_char_strs[s[0]]),
        else => strn(s, s.len),
    };
}

// The str s of nchars characters
pub inline fn strn(comptime s: []const u8, comptime nchars: i64) *B.str {
    const literal = struct {
        const object: common.Str = .{ .class = &common.c.B_strG_methods, .nbytes = s.len, .nchars = nchars, .bytes = s.ptr };
    };
    return @ptrCast(@constCast(&literal.object));
}

pub inline fn bytes(comptime s: []const u8) *B.bytes {
    const literal = struct {
        const object: Bytes = .{ .class = &c.B_bytesG_methods, .nbytes = s.len, .bytes = s.ptr };
    };
    return @ptrCast(@constCast(&literal.object));
}

// The bytes of a file that the module embeds
pub inline fn embedded(data: []const u8) *B.bytes {
    return @ptrCast(c.actBytesFromCStringLength(@ptrCast(data.ptr), @intCast(data.len)));
}

// s == lit, comparing the UTF-8 bytes without making a str (B_str_eq_lit): a
// str that is a node has no bytes of its own
pub inline fn strIs(s: ?*B.str, comptime lit: []const u8) bool {
    const x = toRef(common.Str, s).?;
    if (x.nbytes != lit.len) return false;
    if (x.bytes) |p| return std.mem.eql(u8, p[0..lit.len], lit);
    return c.B_str_eq_lit_leaves(x, @ptrCast(lit.ptr), lit.len);
}

// Collections of the values of a literal or a comprehension's start ///////////

pub inline fn newTuple(values: []const Word) *tuple {
    return tuple.of(values);
}

pub fn newList(values: []const Word) *B.list {
    const l = c.B_listD_new(@intCast(values.len));
    l.length = @intCast(values.len);
    if (l.data) |data| {
        wbar.range(@ptrCast(data), values.len * @sizeOf(Word));
        @memcpy(data[0..values.len], values);
    }
    return @ptrCast(l);
}

pub inline fn packList(comptime T: type, x: anytype) *B.list {
    const l = toRef(common.List, x).?;
    return @ptrCast(if (T == i64) c.B_list_pack_int(l) else c.B_list_pack_float(l));
}

pub inline fn appendListNumber(comptime T: type, x: anytype, value: T) ?*NoneType {
    const l = toRef(common.List, x).?;
    return if (T == i64) c.B_list_append_int(l, value) else c.B_list_append_float(l, value);
}

pub inline fn readListNumber(comptime T: type, x: anytype, i: i64) T {
    return toRef(common.List, x).?.checkedNumber(T, i);
}

pub inline fn newSet(hashable: anytype, values: []const Word) *B.set {
    const s = c.B_set_sized(@ptrCast(@alignCast(hashable)), values.len);
    for (values) |x| _ = c.B_set_add(s, x);
    return @ptrCast(@alignCast(s));
}

pub inline fn newDict(hashable: anytype, items: []const [2]Word) *B.dict {
    const d = c.B_dictG_new(@ptrCast(@alignCast(hashable)), null, null);
    for (items) |kv| _ = c.B_dict_base_setitem(d, kv[0], kv[1]);
    return @ptrCast(d);
}

// Numbers /////////////////////////////////////////////////////////////////////

// Box is the native type of the operands: native.int and the other ints. The
// operators truncate as C's do, and a division by -1 wraps.

pub inline fn div(comptime Box: type, a: Box.Raw, b: Box.Raw) f64 {
    if (b == 0) raise(zeroError(Box, "truediv"));
    return @as(f64, @floatFromInt(a)) / @as(f64, @floatFromInt(b));
}

pub inline fn floordiv(comptime Box: type, a: Box.Raw, b: Box.Raw) Box.Raw {
    if (b == 0) raise(zeroError(Box, "floordiv"));
    if (comptime @typeInfo(Box.Raw).int.signedness == .signed) {
        if (b == -1) return 0 -% a;
    }
    return @divTrunc(a, b);
}

pub inline fn mod(comptime Box: type, a: Box.Raw, b: Box.Raw) Box.Raw {
    if (b == 0) raise(zeroError(Box, "mod"));
    if (comptime @typeInfo(Box.Raw).int.signedness == .signed) {
        if (b == -1) return 0;
    }
    return @rem(a, b);
}

fn zeroError(comptime Box: type, comptime op: []const u8) *common.Exception {
    return @extern(*common.Exception, .{ .name = "B_" ++ Box.type_name ++ "_" ++ op ++ "_zero_error" });
}

pub inline fn pow(comptime Box: type, a: Box.Raw, b: Box.Raw) Box.Raw {
    if (Box.Raw == f64) return c.pow(a, b);
    return @extern(*const fn (Box.Raw, Box.Raw) callconv(.c) Box.Raw, .{ .name = Box.type_name ++ "_pow" })(a, b);
}

// x as a value of Box, or a ValueError if the type does not hold it
pub inline fn convert(comptime Box: type, x: anytype) Box.Raw {
    const T = Box.Raw;
    const name = Box.type_name;
    const max = if (comptime std.mem.eql(u8, name, "u1")) 1 else std.math.maxInt(T);
    if (@typeInfo(T).int.signedness == .signed) {
        if (@typeInfo(@TypeOf(x)).int.signedness == .signed) return @intCast(c.@"$checked_int_from_i64"(x, std.math.minInt(T), max, name));
        return @intCast(c.@"$checked_int_from_u64"(x, max, name));
    }
    if (@typeInfo(@TypeOf(x)).int.signedness == .signed) return @intCast(c.@"$checked_uint_from_i64"(x, max, name));
    return @intCast(c.@"$checked_uint_from_u64"(x, max, name));
}

pub fn bigint(x: i64) *B.bigint {
    return @ptrCast(@alignCast(c.toB_bigint(x)));
}

pub fn bigintText(comptime digits: [:0]const u8) *B.bigint {
    return @ptrCast(@alignCast(c.toB_bigint2(@constCast(digits.ptr))));
}

// Optional scalars ////////////////////////////////////////////////////////////

// An optional value of native type Box outside an object, B_OptionalInt and
// the others in optional.h: two words, so that nothing the collector reads is
// left unset
pub fn Optional(comptime Box: type) type {
    const Storage = switch (@typeInfo(Box.Raw)) {
        .float => f64,
        .bool => u64,
        .int => |i| if (i.signedness == .signed) i64 else u64,
        else => unreachable,
    };
    return extern struct {
        present: u64,
        value: Storage,

        const Self = @This();

        pub const none: Self = .{ .present = 0, .value = 0 };

        pub inline fn some(x: Box.Raw) Self {
            return .{ .present = 1, .value = if (Box.Raw == bool) @intFromBool(x) else x };
        }

        pub inline fn fromBox(x: anytype) Self {
            const b: *const Box = @ptrCast(@alignCast(x orelse return none));
            return some(b.val);
        }

        // From the presence bit and the value of a field
        pub inline fn of(present: bool, x: Box.Raw) Self {
            return if (present) some(x) else none;
        }

        // The value and the presence bit of a field
        pub inline fn parts(o: Self) struct { Box.Raw, bool } {
            return .{ if (o.present != 0) o.get() else std.mem.zeroes(Box.Raw), o.present != 0 };
        }

        pub inline fn get(o: Self) Box.Raw {
            if (Box.Raw == bool) return o.value != 0;
            return if (Storage == f64) o.value else @intCast(o.value);
        }

        pub inline fn box(o: Self) ?*Box {
            return if (o.present != 0) Box.box(o.get()) else null;
        }
    };
}

// An optional scalar field that its declaring class packs holds the value in
// place and its presence bit in a mask word of that class. Any other optional
// field holds a box, null for None. Only the instance struct shows which: a
// class with a method written in C declares no mask words.
pub inline fn getOptional(comptime Box: type, comptime name: []const u8, comptime mask: []const u8, comptime bit: u6, obj: anytype) Optional(Box) {
    if (comptime packs(@TypeOf(obj), mask)) {
        const o = obj.?;
        if (@as(u64, @bitCast(@field(o, mask))) & (@as(u64, 1) << bit) == 0) return .none;
        return .some(@field(o, name));
    }
    return .fromBox(@field(obj.?, name));
}

pub inline fn setOptional(comptime Box: type, comptime name: []const u8, comptime mask: []const u8, comptime bit: u6, value: Optional(Box), obj: anytype) void {
    if (comptime packs(@TypeOf(obj), mask)) {
        const o = obj.?;
        const flag = @as(u64, 1) << bit;
        @field(o, name) = if (value.present != 0) value.get() else std.mem.zeroes(Box.Raw);
        @field(o, mask) = @bitCast((@as(u64, @bitCast(@field(o, mask))) & ~flag) | (if (value.present != 0) flag else 0));
    } else {
        store(&@field(obj.?, name), value.box());
    }
}

// Clears a mask word of a new object
pub inline fn clearOptionals(comptime mask: []const u8, obj: anytype) void {
    if (comptime packs(@TypeOf(obj), mask)) @field(obj.?, mask) = .{};
}

fn packs(comptime Ref: type, comptime mask: []const u8) bool {
    const Instance = @typeInfo(@typeInfo(Ref).optional.child).pointer.child;
    return @typeInfo(Instance) == .@"struct" and @hasField(Instance, mask);
}

// Iterators in the frame of a loop ////////////////////////////////////////////

// The next value of iterator it, null after the last one. The value of an
// optional type can itself be null.
pub inline fn next(it: anytype) ?Word {
    const i: *common.Iterator = @ptrCast(@alignCast(it.?));
    var val: Word = undefined;
    return if (i.class.method.__next__(i, &val)) val else null;
}

// The place of a loop in a list. The body can change the list, also through
// another reference, so each step reads its length and elements again.
pub const ListIterator = struct {
    list: *const common.List,
    index: usize = 0,

    pub inline fn init(list: anytype) ListIterator {
        return .{ .list = toRef(common.List, list).? };
    }

    pub inline fn next(self: *ListIterator) ?Word {
        if (self.index >= self.list.length) return null;
        defer self.index += 1;
        return self.list.at(self.index);
    }

    pub inline fn nextNumber(self: *ListIterator, comptime T: type) ?T {
        if (self.index >= self.list.length) return null;
        defer self.index += 1;
        return self.list.number(T, self.index);
    }
};

// The place of a loop in an array of T, or in an array whose elements have a
// type that the loop does not know: T is Word then and next gives their boxes
pub fn ArrayIterator(comptime T: type) type {
    if (T == Word) return FrameIterator(array.IteratorD_array, array.Array, struct {
        inline fn start(it: *array.IteratorD_array, src: ?*array.Array) void {
            it.* = .{ .class = @ptrCast(&c.B_IteratorD_arrayG_methods), .src = src, .next = 0 };
        }
    }.start);
    return struct {
        array: *const array.Array,
        index: usize = 0,

        pub inline fn init(source: anytype) @This() {
            return .{ .array = toRef(array.Array, source).? };
        }

        pub inline fn next(self: *@This()) ?T {
            if (self.index >= self.array.length) return null;
            defer self.index += 1;
            return elements(T, self.array)[self.index];
        }
    };
}

// The next element of it, an iterator object over an array of T
pub inline fn nextRaw(comptime T: type, it: anytype) ?T {
    const i: *array.IteratorD_array = @ptrCast(@alignCast(it.?));
    const src = i.src.?;
    if (i.next >= src.length) return null;
    const x = elements(T, src)[@intCast(i.next)];
    i.next += 1;
    return x;
}

// The next key of it, an iterator object over a dict that has int keys
pub inline fn dictIntNext(it: Word) ?i64 {
    var key: i64 = undefined;
    return if (intNext(it, &key)) key else null;
}

const intNext = worker("B_dict_i64_next", *const fn (Word, *i64) callconv(.c) bool);

inline fn elements(comptime T: type, a: *const array.Array) [*]T {
    return @ptrCast(@alignCast(a.data.?));
}

// The iterator object T of base in the frame of a loop over a Source,
// where start sets it up
fn FrameIterator(comptime T: type, comptime Source: type, comptime start: anytype) type {
    return struct {
        object: T,

        pub inline fn init(source: anytype) @This() {
            var self: @This() = undefined;
            _ = start(&self.object, toRef(Source, source));
            return self;
        }

        pub inline fn next(self: *@This()) ?Word {
            return rt.next(@as(?*T, &self.object));
        }
    };
}

pub const IlistIterator = FrameIterator(ilist.IteratorD_ilist, native.ilist, c.B_ilist_iter_init);
pub const StrIterator = FrameIterator(str_types.IteratorD_str, common.Str, c.B_str_iter_init);
pub const BytesIterator = FrameIterator(str_types.IteratorD_bytes, Bytes, c.B_bytes_iter_init);
pub const BytearrayIterator = FrameIterator(str_types.IteratorD_bytearray, native.bytearray, c.B_bytearray_iter_init);
pub const DictKeys = FrameIterator(dict.IteratorD_dict, anyopaque, c.@"$dictD_U_keys_init");
pub const DictValues = FrameIterator(dict.IteratorD_dict_values, anyopaque, c.@"$dictD_U_values_init");
pub const DictItems = FrameIterator(dict.IteratorD_dict_items, anyopaque, c.@"$dictD_U_items_init");

// The place of a loop over the keys of a dict that has int keys
pub const DictIntKeys = struct {
    keys: DictKeys,

    pub inline fn init(source: anytype) DictIntKeys {
        return .{ .keys = .init(source) };
    }

    pub inline fn next(self: *DictIntKeys) ?i64 {
        return dictIntNext(&self.keys.object);
    }
};

// Where base has no function that sets all of the iterator up, the class goes
// in here, so that the compiler knows what __next__ is

pub const BitarrayIterator = FrameIterator(bitarray.IteratorD_bitarray, bitarray.Bitarray, struct {
    inline fn start(it: *bitarray.IteratorD_bitarray, src: ?*bitarray.Bitarray) void {
        it.* = .{ .class = @ptrCast(&c.B_IteratorD_bitarrayG_methods), .src = src, .next = 0 };
    }
}.start);

pub const BitsetIterator = FrameIterator(bitset.IteratorD_bitset, bitset.Bitset, struct {
    inline fn start(it: *bitset.IteratorD_bitset, src: ?*bitset.Bitset) void {
        it.* = .{ .class = @ptrCast(&c.B_IteratorD_bitsetG_methods), .src = src, .next = 0 };
    }
}.start);

pub const SetIterator = FrameIterator(set.IteratorD_set, set.Set, struct {
    inline fn start(it: *set.IteratorD_set, src: ?*set.Set) void {
        it.* = .{ .class = @ptrCast(&c.B_IteratorD_setG_methods), .src = src };
    }
}.start);

pub const IsetIterator = FrameIterator(iset.Iset.Iter, native.iset, struct {
    inline fn start(it: *iset.Iset.Iter, src: ?*native.iset) void {
        c.B_iset_iter_start(it, src);
        it.class = @ptrCast(&c.B_IteratorD_isetG_methods);
    }
}.start);

pub const IdictKeys = IdictIterator(&c.B_IteratorD_idict_keysG_methods);
pub const IdictValues = IdictIterator(&c.B_IteratorD_idict_valuesG_methods);
pub const IdictItems = IdictIterator(&c.B_IteratorD_idict_itemsG_methods);

fn IdictIterator(comptime class: *Class) type {
    return FrameIterator(idict.Idict.Iter, native.idict, struct {
        inline fn start(it: *idict.Idict.Iter, src: ?*native.idict) void {
            c.B_idict_iter_start(it, src);
            it.class = @ptrCast(class);
        }
    }.start);
}

// A step of an iterator that is no loop: whether there is a value, and the
// value
pub fn Maybe(comptime T: type) type {
    return struct {
        just: bool,
        val: T,

        pub inline fn from(value: ?T) @This() {
            return if (value) |v| .{ .just = true, .val = v } else .{ .just = false, .val = undefined };
        }
    };
}

// The operations that the compiler picks for a receiver of a known type ///////

// Bind the runtime's workers by their exported symbols. The dictionary
// and the witness identity check must use the same runtime instance.
pub const B_dict_i64_get = worker("B_dict_i64_get", *const fn (Word, i64, Word) callconv(.c) Word);
pub const B_dict_i64_getitem = worker("B_dict_i64_getitem", *const fn (Word, i64, Word) callconv(.c) Word);
pub const B_dict_i64_contains = worker("B_dict_i64_contains", *const fn (Word, i64) callconv(.c) bool);
pub const B_dict_i64_setitem = worker("B_dict_i64_setitem", *const fn (Word, i64, Word) callconv(.c) ?*NoneType);
pub const B_dict_i64_setdefault = worker("B_dict_i64_setdefault", *const fn (Word, i64, Word) callconv(.c) Word);
pub const B_dict_i64_pop = worker("B_dict_i64_pop", *const fn (Word, i64, Word) callconv(.c) Word);
pub const B_dict_i64_delitem = worker("B_dict_i64_delitem", *const fn (Word, i64) callconv(.c) ?*NoneType);

inline fn arrayItem(comptime T: type, a: anytype, index: i64) *T {
    const x = toRef(array.Array, a).?;
    if (index < 0 or index >= x.length) c.B_array_index_error(index);
    return &elements(T, x)[@intCast(index)];
}

pub inline fn arrayD_U__getitem_int(a: anytype, index: i64) i64 {
    return arrayItem(i64, a, index).*;
}

pub inline fn arrayD_U__getitem_float(a: anytype, index: i64) f64 {
    return arrayItem(f64, a, index).*;
}

pub inline fn arrayD_U__setitem_int(a: anytype, index: i64, value: i64) ?*NoneType {
    arrayItem(i64, a, index).* = value;
    return null;
}

pub inline fn arrayD_U__setitem_float(a: anytype, index: i64, value: f64) ?*NoneType {
    arrayItem(f64, a, index).* = value;
    return null;
}

pub inline fn arrayD_U__len(a: anytype) i64 {
    return toRef(array.Array, a).?.length;
}

// The start and the end of range(start, stop). Without a stop it is range(0, start).
pub inline fn bounds(start: i64, stop: anytype) struct { start: i64, end: i64 } {
    return if (stop.present != 0) .{ .start = start, .end = stop.value } else .{ .start = 0, .end = start };
}

// Loops over arrays of floats //////////////////////////////////////////////////

// What the fast version of a loop uses, which LoopOpt planned and which checks
// the lengths of its arrays before it starts

pub const reduceRows = reduce.reduceRows;
pub const orderedDot = reduce.orderedDot;
pub const orderedRows = reduce.orderedRows;

pub inline fn floats(a: anytype) [*]f64 {
    return elements(f64, toRef(array.Array, a).?);
}

// As reduceRows, for a src whose columns are not next to each other. False
// leaves dst untouched, where there is no memory for the copies.
pub fn reducePanels(comptime T: type, comptime seed: T, rows: i64, depth: i64, cols: i64, dst: [*]T, terms: anytype, src: [*]const T) bool {
    const work = workspace(depth, reduce.panel_columns) orelse return false;
    reduce.reducePanels(T, seed, rows, depth, cols, dst, terms, src, work);
    return true;
}

// A copy of the matrix src, of rows by cols, in which the elements of a column
// are next to each other, or null where there is no memory for it
pub fn transposed(src: [*]const f64, rows: i64, cols: i64) ?[*]f64 {
    const copy = workspace(rows, cols) orelse return null;
    var j: i64 = 0;
    while (j < cols) : (j += 1) {
        var i: i64 = 0;
        while (i < rows) : (i += 1) copy[@intCast(j * rows + i)] = src[@intCast(i * cols + j)];
    }
    return copy;
}

// Memory for rows * cols floats, which the collector does not search for
// pointers, or null where that is more than 8 MiB
fn workspace(rows: i64, cols: i64) ?[*]f64 {
    if (cols > @divTrunc((8 << 20) / @sizeOf(f64), rows)) return null;
    return @ptrCast(@alignCast(common.c.acton__allocator.malloc_atomic(@as(usize, @intCast(rows * cols)) * @sizeOf(f64))));
}

// The floats of the matrix m, if it has that many rows, each of at least columns
// elements, that fill its array row by row, or else null
pub inline fn denseRows(m: anytype, class: anytype, rows: i64, columns: i64) ?[*]f64 {
    const x = m.?;
    if (rows <= 0 or rows > x._rows or columns > x._columns or !isDense(m, class, x._rows, x._columns)) return null;
    const size = std.math.mul(i64, rows, x._columns) catch return null;
    return if (size > arrayD_U__len(x._data)) null else floats(x._data);
}

// The eight floats from index start on
pub inline fn loadFloats(a: anytype, start: i64) vec8 {
    const x = toRef(array.Array, a).?;
    if (start < 0 or start > x.length - 8) c.B_array_index_error(if (start < 0 or start >= x.length) start else x.length);
    return elements(f64, x)[@intCast(start)..][0..8].*;
}

// Stores values from index start on, up to an index outside the array
pub inline fn storeFloats(a: anytype, start: i64, values: vec8) void {
    const x = toRef(array.Array, a).?;
    if (start >= 0 and start <= x.length - 8) {
        elements(f64, x)[@intCast(start)..][0..8].* = values;
    } else {
        for (@as([8]f64, values), 0..) |value, i| arrayItem(f64, a, start +% @as(i64, @intCast(i))).* = value;
    }
}

// Whether m, of the class in base, is a matrix of rows by columns elements
// that fill its array row by row
pub inline fn isDense(m: anytype, class: anytype, rows: i64, columns: i64) bool {
    const x = m.?;
    return @as(*const Class, @ptrCast(x.class)) == @as(*const Class, @ptrCast(class)) and x._rows == rows and x._columns == columns and
        x._offset == 0 and x._row_stride == columns and x._column_stride == 1;
}

extern fn acton_sme_product(rows: i64, depth: i64, cols: i64, a: [*]const f64, b: [*]const f64, dst: [*]f64) callconv(.c) bool;

// Stores the product of the dense matrices a and b, in which each sum is a
// series of fused multiply-adds, with the matrix unit of the processor. False
// leaves dst untouched. Only macOS on arm64 has a way to ask for the unit.
pub inline fn tryProduct(rows: i64, depth: i64, cols: i64, a: [*]const f64, b: [*]const f64, dst: [*]f64) bool {
    const target = @import("builtin").target;
    if (comptime target.os.tag != .macos or target.cpu.arch != .aarch64) return false;
    return acton_sme_product(rows, depth, cols, a, b, dst);
}

inline fn bitarrayBit(a: *bitarray.Bitarray, index: i64) struct { word: *u64, mask: u64 } {
    if (index < 0 or index >= a.length) c.B_bitarray_index_error(index);
    const i: u64 = @intCast(index);
    return .{ .word = &a.data.?[i >> 6], .mask = @as(u64, 1) << @intCast(i & 63) };
}

pub inline fn bitarrayD_U__getitem__(a: anytype, index: i64) bool {
    const bit = bitarrayBit(toRef(bitarray.Bitarray, a).?, index);
    return bit.word.* & bit.mask != 0;
}

pub inline fn bitarrayD_U__setitem__(a: anytype, index: i64, value: bool) ?*NoneType {
    const x = toRef(bitarray.Bitarray, a).?;
    const bit = bitarrayBit(x, index);
    const old = bit.word.* & bit.mask != 0;
    if (value) bit.word.* |= bit.mask else bit.word.* &= ~bit.mask;
    if (old != value) x.count += if (value) 1 else -1;
    return null;
}

pub inline fn bitarrayD_U__len(a: anytype) i64 {
    return toRef(bitarray.Bitarray, a).?.length;
}

pub inline fn bitsetD_U__contains__(s: anytype, elem: i64) bool {
    const x = toRef(bitset.Bitset, s).?;
    if (elem < 0 or elem >= x.capacity) return false;
    const i: u64 = @intCast(elem);
    return (x.data.?[i >> 6] >> @intCast(i & 63)) & 1 != 0;
}

pub inline fn bitsetD_U__containsnot__(s: anytype, elem: i64) bool {
    return !bitsetD_U__contains__(s, elem);
}

pub inline fn bitsetD_U_add(s: anytype, elem: i64) ?*NoneType {
    const x = toRef(bitset.Bitset, s).?;
    if (elem < 0 or elem >= x.capacity) raise(&c.B_bitset_element_error);
    const i: u64 = @intCast(elem);
    const word = &x.data.?[i >> 6];
    const mask = @as(u64, 1) << @intCast(i & 63);
    if (word.* & mask == 0) {
        word.* |= mask;
        x.count += 1;
    }
    return null;
}

pub inline fn bitsetD_U_discard(s: anytype, elem: i64) ?*NoneType {
    const x = toRef(bitset.Bitset, s).?;
    if (elem >= 0 and elem < x.capacity) {
        const i: u64 = @intCast(elem);
        const word = &x.data.?[i >> 6];
        const mask = @as(u64, 1) << @intCast(i & 63);
        if (word.* & mask != 0) {
            word.* &= ~mask;
            x.count -= 1;
        }
    }
    return null;
}

pub inline fn bitsetD_U__len(s: anytype) i64 {
    return toRef(bitset.Bitset, s).?.count;
}

pub inline fn dictD_U__len(d: anytype) i64 {
    return toRef(dict.Dict, d).?.val.numelements;
}

pub inline fn idictD_U__len(d: anytype) i64 {
    return toRef(idict.Idict, d).?.val.numelements;
}

pub inline fn flatdictD_U__len(d: anytype) i64 {
    return toRef(Flatdict, d).?.len();
}

pub inline fn setD_U__len(s: anytype) i64 {
    return toRef(set.Set, s).?.val.numelements;
}

pub inline fn isetD_U__len(s: anytype) i64 {
    return toRef(iset.Iset, s).?.val.numelements;
}

// The builtin operations that C has as inline functions, by their C names.
// worker takes these in place of a symbol.
const inlined = struct {
    pub inline fn B_str_len(s: ?*B.str) i64 {
        return toRef(common.Str, s).?.nchars;
    }

    pub inline fn B_bytes_len(s: ?*B.bytes) i64 {
        return toRef(Bytes, s).?.nbytes;
    }

    pub inline fn B_bytearray_len(s: ?*B.bytearray) i64 {
        return @as(*const Bytearray, @ptrCast(@alignCast(s.?))).nbytes;
    }

    pub inline fn B_str_eq(a: ?*B.str, b: ?*B.str) bool {
        const x = toRef(common.Str, a).?;
        const y = toRef(common.Str, b).?;
        if (x == y) return true;
        if (x.nbytes != y.nbytes) return false;
        if (x.bytes) |p| if (y.bytes) |q| {
            const n: usize = @intCast(x.nbytes);
            return std.mem.eql(u8, p[0..n], q[0..n]);
        };
        return c.B_str_eq_leaves(x, y);
    }

    pub inline fn B_list_base_len(l: ?*B.list) i64 {
        return toRef(common.List, l).?.length;
    }

    pub inline fn B_list_base_getitem(l: ?*B.list, n: i64) Word {
        return toRef(common.List, l).?.getitem(n);
    }

    pub inline fn B_ilist_len(l: ?*B.ilist) i64 {
        return toRef(ilist.Ilist, l).?.length;
    }

    pub inline fn B_list_base_iadd(l: ?*B.list, other: ?*B.list) ?*B.list {
        _ = c.B_list_base_extend(@ptrCast(l), @ptrCast(other));
        return l;
    }

    pub inline fn B_list_base_irepeat(l: ?*B.list, n: i64) ?*B.list {
        c.B_list_base_imul(@ptrCast(l), n);
        return l;
    }

    pub inline fn B_float_bool(x: ?*B.float) bool {
        return x.?.val != 0;
    }

    pub inline fn B_bool_bool(x: ?*B.@"bool") bool {
        return x.?.val;
    }

    pub inline fn B_int_bool(x: ?*B.int) bool {
        return x.?.val != 0;
    }

    pub inline fn B_i32_bool(x: ?*B.@"i32") bool {
        return x.?.val != 0;
    }

    pub inline fn B_i16_bool(x: ?*B.@"i16") bool {
        return x.?.val != 0;
    }

    pub inline fn B_i8_bool(x: ?*B.@"i8") bool {
        return x.?.val != 0;
    }

    pub inline fn B_u64_bool(x: ?*B.@"u64") bool {
        return x.?.val != 0;
    }

    pub inline fn B_u32_bool(x: ?*B.@"u32") bool {
        return x.?.val != 0;
    }

    pub inline fn B_u16_bool(x: ?*B.@"u16") bool {
        return x.?.val != 0;
    }

    pub inline fn B_u8_bool(x: ?*B.@"u8") bool {
        return x.?.val != 0;
    }

    pub inline fn B_u1_bool(x: ?*B.@"u1") bool {
        return x.?.val != 0;
    }
};

const Bytearray = common.Bytearray;

// The builtin operation that C calls name, a function of type F: the inline
// function above, or the one in base
pub fn worker(comptime name: []const u8, comptime F: type) if (@hasDecl(inlined, name)) @TypeOf(@field(inlined, name)) else F {
    if (@hasDecl(inlined, name)) return @field(inlined, name);
    return @extern(F, .{ .name = name });
}

// Closures ////////////////////////////////////////////////////////////////////

pub const Cont = function.Cont;
pub const proc = function.Proc;
pub const action = function.Action;
pub const mut = function.Mut;
pub const pure = function.Pure;
pub const ContG_class = function.ContClass;
pub const procG_class = function.ProcClass;
pub const actionG_class = function.ActionClass;
pub const mutG_class = function.MutClass;
pub const pureG_class = function.PureClass;
pub const ContG_methods = &c.@"$ContG_methods";
pub const procG_methods = &c.@"$procG_methods";
pub const actionG_methods = &c.@"$actionG_methods";
pub const mutG_methods = &c.@"$mutG_methods";
pub const pureG_methods = &c.@"$pureG_methods";

// Calls of a function value f with args, a tuple of references. An action
// returns the message that it sends, and a proc or a continuation what the
// runtime does next.

pub inline fn callAction(f: anytype, args: anytype) ?*B.Msg {
    return callMethod(?*B.Msg, f, "__asyn__", args);
}

pub inline fn callProc(f: anytype, args: anytype) R {
    return callMethod(R, f, "__call__", args);
}

pub inline fn callFunction(comptime Result: type, f: anytype, args: anytype) Result {
    return callMethod(Result, f, "__eval__", args);
}

inline fn callMethod(comptime Result: type, f: anytype, comptime name: []const u8, args: anytype) Result {
    const params: [1 + args.len]type = @splat(Word);
    const Method = @Fn(&params, &@splat(.{}), Result, .{ .@"callconv" = .c });
    const method: *const Method = @ptrCast(@field(f.?.class, name));
    var words: @Tuple(&params) = undefined;
    words[0] = f;
    inline for (args, 1..) |arg, i| words[i] = arg;
    return @call(.auto, method, words);
}

// The classes that most closures share: Cont R1 to R8, Proc0 R1 to R4 and
// Action0 to Action3 R1, which hold 1 to 8 references
pub const ContClass = function.ContShared;
pub const Proc0Class = function.Proc0Shared;
pub const Action0G_class = function.Action0Class;
pub const Action1G_class = function.Action1Class;
pub const Action2G_class = function.Action2Class;
pub const Action3G_class = function.Action3Class;
pub const Cont_R1 = function.ContR1;
pub const Cont_R2 = function.ContR2;
pub const Cont_R3 = function.ContR3;
pub const Cont_R4 = function.ContR4;
pub const Cont_R5 = function.ContR5;
pub const Cont_R6 = function.ContR6;
pub const Cont_R7 = function.ContR7;
pub const Cont_R8 = function.ContR8;
pub const Proc0_R1 = function.Proc0R1;
pub const Proc0_R2 = function.Proc0R2;
pub const Proc0_R3 = function.Proc0R3;
pub const Proc0_R4 = function.Proc0R4;
pub const Action_R1 = function.ActionR1;
pub const cont_class_init = c.@"$cont_class_init";
pub const cont_restore = c.@"$cont_restore";
pub const proc0_class_init = c.@"$proc0_class_init";
pub const proc0_restore = c.@"$proc0_restore";
pub inline fn action0_class_init(methods: *function.Action0Class, class_name: [*:0]u8, asyn: anytype, restore: *const ActionRestore) void {
    c.@"$action0_class_init"(methods, class_name, @ptrCast(asyn), restore);
}

pub inline fn action1_class_init(methods: *function.Action1Class, class_name: [*:0]u8, asyn: anytype, restore: *const ActionRestore) void {
    c.@"$action1_class_init"(methods, class_name, @ptrCast(asyn), restore);
}

pub inline fn action2_class_init(methods: *function.Action2Class, class_name: [*:0]u8, asyn: anytype, restore: *const ActionRestore) void {
    c.@"$action2_class_init"(methods, class_name, @ptrCast(asyn), restore);
}

pub inline fn action3_class_init(methods: *function.Action3Class, class_name: [*:0]u8, asyn: anytype, restore: *const ActionRestore) void {
    c.@"$action3_class_init"(methods, class_name, @ptrCast(asyn), restore);
}

pub const action_r1_restore = c.@"$action_r1_restore";

// A new closure of layout Refs, one of those above, that holds refs
pub inline fn closure(comptime Refs: type, methods: anytype, refs: @FieldType(Refs, "refs")) *Refs {
    const p: *Refs = @ptrCast(@alignCast(common.make(.normal, methods, @sizeOf(Refs))));
    p.refs = refs;
    return p;
}

// The layout that serializes the closures of a class of their own
pub const ClosureField = serialize.ClosureField;
pub const ClosureLayout = serialize.ClosureLayout;
pub const closure_serialize = c.@"$closure_serialize";

// self, or a new closure if it is null, with the captures that state has next
pub inline fn closure_deserialize(self: anytype, layout: *const ClosureLayout, state: ?*State) @TypeOf(self) {
    return @ptrCast(@alignCast(c.@"$closure_deserialize"(self, layout, state)));
}

pub fn closureLayout(comptime T: type, methods: anytype, fields: []const ClosureField) ClosureLayout {
    return .{
        .size = @sizeOf(T),
        .methods = methods,
        .kind = @backingInt(kindOf(T)),
        .field_count = fields.len,
        .fields = fields.ptr,
    };
}

pub const Cell = cell.Cell;

pub inline fn CellG_new(value: anytype) *Cell {
    return c.@"$CellG_new"(toRef(anyopaque, value));
}

// Continuations, messages and actors //////////////////////////////////////////

pub const R = function.R;

pub inline fn R_CONT(cont: anytype, value: anytype) R {
    return .proceed(toRef(Cont, cont), toRef(anyopaque, value));
}

pub inline fn R_DONE(value: anytype) R {
    return .{ .tag = @backingInt(Tag.done), .cont = null, .value = toRef(anyopaque, value) };
}

pub inline fn R_FAIL(value: anytype) R {
    return .{ .tag = @backingInt(Tag.fail), .cont = null, .value = toRef(anyopaque, value) };
}

pub inline fn SKIPRES(cont: anytype) @TypeOf(cont) {
    return cont;
}

// enum $RTAG in builtin.h
const Tag = enum(c_uint) { done, fail, cont, wait };

// The reference x as one to T
inline fn toRef(comptime T: type, x: anytype) ?*T {
    return if (@TypeOf(x) == @TypeOf(null)) null else @ptrCast(@alignCast(@constCast(x)));
}

// Generated code passes these any reference: an actor of its own class, a
// closure or null.

pub inline fn ASYNC(actor: anytype, cont: anytype) ?*B.Msg {
    return @ptrCast(@alignCast(c.@"$ASYNC"(toRef(ActorHeader, actor), toRef(Cont, cont))));
}

pub inline fn AFTER(delay: anytype, cont: anytype) ?*B.Msg {
    return @ptrCast(@alignCast(c.@"$AFTER"(toRef(native.float, delay), toRef(Cont, cont))));
}

pub inline fn AFTER_NOW(delay: anytype, cont: anytype) ?*B.Msg {
    return @ptrCast(@alignCast(c.@"$AFTER_NOW"(toRef(native.float, delay), toRef(Cont, cont))));
}

pub inline fn AWAIT(cont: anytype, msg: anytype) R {
    return c.@"$AWAIT"(toRef(Cont, cont), toRef(native.Msg, msg));
}

pub inline fn COMPLETED(value: anytype) ?*B.Msg {
    return @ptrCast(@alignCast(c.@"$COMPLETED"(toRef(anyopaque, value))));
}

pub inline fn CONSTCONT(value: anytype, cont: anytype) ?*Cont {
    return c.@"$CONSTCONT"(toRef(anyopaque, value), toRef(Cont, cont));
}

pub inline fn PUSH_C(cont: anytype) R {
    return c.@"$PUSH_C"(toRef(Cont, cont));
}

pub const PUSHF_C = PUSH_C;
pub const POP_C = c.@"$POP_C";
pub const DROP_C = c.@"$DROP_C";

pub inline fn ConstructionBegin() ?*B.Actor {
    return @ptrCast(c.@"$ConstructionBegin"());
}


pub inline fn ConstructionEnter(actor: anytype) ?*NoneType {
    return c.@"$ConstructionEnter"(toRef(ActorHeader, actor));
}

pub inline fn ConstructionEnd(parent: anytype) ?*NoneType {
    return c.@"$ConstructionEnd"(toRef(ActorHeader, parent));
}

pub inline fn ConstructionAbort(parent: anytype, e: anytype) ?*NoneType {
    return c.@"$ConstructionAbort"(toRef(ActorHeader, parent), toRef(Exception, e));
}

pub inline fn ConstructionStartup(actor: anytype) ?*NoneType {
    return c.@"$ConstructionStartup"(toRef(ActorHeader, actor));
}

// Has finalizer run for actor when it is garbage, if its class has a
// __cleanup__ of its own
pub inline fn installFinalizer(actor: anytype, cleanup: anytype, finalizer: *const Finalizer) void {
    if (@as(?*const anyopaque, @ptrCast(cleanup)) != @as(?*const anyopaque, @ptrCast(&c.B_ActorD___cleanup__)))
        c.@"$InstallFinalizer"(toRef(anyopaque, actor), finalizer);
}

// Exceptions //////////////////////////////////////////////////////////////////

pub inline fn RAISE(e: anytype) noreturn {
    c.@"$RAISE"(toRef(common.Exception, e).?);
}

pub const DROP = c.@"$DROP";

pub inline fn ASSERT(cond: bool, message: anytype) Word {
    return c.@"$ASSERT"(cond, toRef(common.Str, message));
}

pub inline fn exceptionShow(show: anytype, e: anytype) ?*Exception {
    return c.@"$exceptionShow"(toRef(common.Show, show), toRef(Exception, e));
}

pub inline fn raiseValueError(message: anytype) Word {
    return c.@"$raiseValueError"(toRef(common.Str, message));
}

inline fn raise(e: *common.Exception) noreturn {
    @branchHint(.cold);
    c.@"$RAISE"(e);
}

// Ends the program with message, for the safety checks of Zig in a generated
// module (codegen.zig)
pub fn panic(message: []const u8) noreturn {
    @extern(*const fn ([*]const u8, usize) callconv(.c) noreturn, .{ .name = "acton_zig_panic" })(message.ptr, message.len);
}

// How the body of a try left it, which its caller carries out
pub const Exit = enum(c_int) { ended, returned, broke, continued };

pub const Outcome = union(enum) {
    ended,
    returned,
    broke,
    continued,
    raised: *Exception,
};

// Runs the body of a try, __body__ of Body, on state, the variables that it uses,
// under an exception frame ($sync_try in rts.c)
pub inline fn attempt(comptime Body: type, state: Body) Outcome {
    var s = state;
    var exit: c_int = 0;
    if (c.@"$sync_try"(@ptrCast(&Body.__body__), @ptrCast(&s), &exit)) |e| return .{ .raised = e };
    return switch (@as(Exit, @fromBackingInt(@intCast(exit)))) {
        .ended => .ended,
        .returned => .returned,
        .broke => .broke,
        .continued => .continued,
    };
}

// The exceptions that carry return, break and continue through a finally
pub const SEQ = Jump("struct $SEQ");
pub const BRK = Jump("struct $BRK");
pub const CNT = Jump("struct $CNT");
pub const RET = extern struct {
    class: *Class,
    error_message: ?*common.Str,
    exception_show: ?*anyopaque,
    val: ?*Value,

    pub const c_name = "struct $RET";
    pub const c_fields = .{ .exception_show = "_exception_show" };
};
pub const SEQG_methods = &c.@"$SEQG_methods";
pub const BRKG_methods = &c.@"$BRKG_methods";
pub const CNTG_methods = &c.@"$CNTG_methods";
pub const RETG_methods = &c.@"$RETG_methods";
pub const SEQG_new = c.@"$SEQG_new";
pub const BRKG_new = c.@"$BRKG_new";
pub const CNTG_new = c.@"$CNTG_new";

pub inline fn RETG_new(value: anytype) *RET {
    return c.@"$RETG_new"(toRef(Value, value));
}

fn Jump(comptime name: []const u8) type {
    return extern struct {
        class: *Class,
        error_message: ?*common.Str,
        exception_show: ?*anyopaque,

        pub const c_name = name;
        pub const c_fields = .{ .exception_show = "_exception_show" };
    };
}

// Serialization ///////////////////////////////////////////////////////////////

pub const register = c.@"$register";
pub const step_serialize = c.@"$step_serialize";
pub const step_deserialize = c.@"$step_deserialize";

// Stores the next value of state in slot, a field that holds a reference
pub inline fn deserialize(slot: anytype, state: ?*State) void {
    store(slot, @ptrCast(@alignCast(step_deserialize(state))));
}

pub inline fn serializeRaw(comptime Box: type, value: anytype, state: ?*State) void {
    c.@"$val_serialize"(Box.id, @ptrCast(@constCast(value)), state);
}

pub inline fn deserializeRaw(comptime Box: type, state: ?*State) Box.Raw {
    var w = c.@"$val_deserialize"(state);
    // A pointer comes back null whatever its row holds
    if (Box.Raw == ?*anyopaque) return null;
    var value: Box.Raw = undefined;
    @memcpy(std.mem.asBytes(&value), std.mem.asBytes(&w)[0..@sizeOf(Box.Raw)]);
    return value;
}

// Tells state that obj stands for the row that it read last ($DREGISTER)
pub const dregister = c.@"$dregister";

// Formatting //////////////////////////////////////////////////////////////////

// The str that text, a format of Acton's % operator, makes of a tuple of
// values, each an integer, a float or a str
pub inline fn format(text: []const u8, values: anytype) *B.str {
    var args: [values.len]FormatArg = undefined;
    inline for (&args, values) |*arg, value| arg.* = .of(value);
    return @ptrCast(c.str_format(text.ptr, @intCast(text.len), &args, args.len));
}

pub const None_str = declared(c, "B_None_str", **B.str);
pub const str_from_str = declared(c, "B_str_from_str", *const fn (?*B.str) callconv(.c) *B.str);
pub const str_concat = declared(c, "B_str_concat", *const fn (i64, [*]const *B.str) callconv(.c) *B.str);
pub const bytes_concat = declared(c, "B_bytes_concat", *const fn (i64, [*]const *B.bytes) callconv(.c) *B.bytes);

// name of C, which declarations has as well, by the types of generated code
fn declared(comptime declarations: type, comptime name: []const u8, comptime T: type) T {
    if (!@hasDecl(declarations, name)) @compileError(name ++ " is not declared");
    return @extern(T, .{ .name = name });
}

// Protocol witnesses of the types that Acton does not declare /////////////////

pub const EqOpt = common.Opaque("struct $EqOpt");
pub const EqTuple = common.Opaque("struct $EqTuple");
pub const OrdTuple = common.Opaque("struct $OrdTuple");
pub const HashableTuple = common.Opaque("struct $HashableTuple");
pub const ShowOpt = common.Opaque("struct $ShowOpt");
pub const ShowTuple = common.Opaque("struct $ShowTuple");
pub const BoolOpt = common.Opaque("struct $BoolOpt");
pub const BoolTuple = common.Opaque("struct $BoolTuple");
pub const IdentityActor = common.Opaque("struct $IdentityActor");

pub inline fn EqOptG_new(w: anytype) *EqOpt {
    return c.@"$EqOptG_new"(toRef(common.Eq, w));
}

pub inline fn EqTupleG_new(w: anytype) *EqTuple {
    return c.@"$EqTupleG_new"(toRef(tuple, w));
}

pub inline fn OrdTupleG_new(w: anytype) *OrdTuple {
    return c.@"$OrdTupleG_new"(toRef(tuple, w));
}

pub inline fn HashableTupleG_new(w: anytype) *HashableTuple {
    return c.@"$HashableTupleG_new"(toRef(tuple, w));
}

pub inline fn ShowOptG_new(w: anytype) *ShowOpt {
    return c.@"$ShowOptG_new"(toRef(common.Show, w));
}

pub inline fn ShowTupleG_new(w: anytype) *ShowTuple {
    return c.@"$ShowTupleG_new"(toRef(tuple, w));
}

pub inline fn ShowTupleJoin(a: anytype, b: anytype) ?*common.Show {
    return c.@"$ShowTupleJoin"(toRef(common.Show, a), toRef(common.Show, b));
}

pub inline fn BoolOptG_new(w: anytype) *BoolOpt {
    return c.@"$BoolOptG_new"(toRef(common.Bool, w));
}
pub const BoolTupleG_new = c.@"$BoolTupleG_new";
pub const IdentityActorG_new = c.@"$IdentityActorG_new";
pub const wEqNone = &c.@"$wEqNone";
pub const wShowNone = &c.@"$wShowNone";
pub const wBoolNone = &c.@"$wBoolNone";

// What this file links to /////////////////////////////////////////////////////

const Exception = common.Opaque("struct B_BaseException");
const Finalizer = fn (?*anyopaque, ?*anyopaque) callconv(.c) void;

pub const c = struct {
    pub extern fn acton_gc_descriptor(bitmap: [*]const usize, words: usize) usize;

    pub extern var B_int_small: [small_count]native.int;
    pub extern var B_True: *native.bool;
    pub extern var B_False: *native.bool;
    pub extern fn toB_cptr(p: ?*anyopaque) ?*native.cptr;
    pub extern fn toB_bigint(n: i64) *native.bigint;
    pub extern fn toB_bigint2(digits: [*:0]u8) *native.bigint;
    pub extern fn pow(x: f64, y: f64) f64;
    pub extern fn @"$checked_int_from_i64"(x: i64, min: i64, max: i64, name: [*:0]const u8) i64;
    pub extern fn @"$checked_uint_from_i64"(x: i64, max: u64, name: [*:0]const u8) u64;
    pub extern fn @"$checked_int_from_u64"(x: u64, max: i64, name: [*:0]const u8) i64;
    pub extern fn @"$checked_uint_from_u64"(x: u64, max: u64, name: [*:0]const u8) u64;

    pub extern var ascii_char_strs: [128]common.Str;
    pub extern var null_struct: common.Str;
    pub extern var B_None_str: *common.Str;
    pub extern var B_bytesG_methods: Class;
    pub extern fn actBytesFromCStringLength(data: [*:0]const u8, len: i64) *Bytes;
    pub extern fn B_str_eq_leaves(a: *common.Str, b: *common.Str) bool;
    pub extern fn B_str_eq_lit_leaves(s: *common.Str, lit: [*:0]const u8, n: i64) bool;
    pub extern fn B_str_from_str(s: ?*common.Str) *common.Str;
    pub extern fn B_str_concat(n: i64, parts: [*]const *common.Str) *common.Str;
    pub extern fn B_bytes_concat(n: i64, parts: [*]const *Bytes) *Bytes;
    pub extern fn str_format(format: [*]const u8, nbytes: i64, args: [*]const FormatArg, nargs: i64) *common.Str;

    pub extern fn B_list_pack_int(l: *common.List) *common.List;
    pub extern fn B_list_pack_float(l: *common.List) *common.List;
    pub extern fn B_list_append_int(l: *common.List, x: i64) ?*NoneType;
    pub extern fn B_list_append_float(l: *common.List, x: f64) ?*NoneType;
    pub extern fn B_listD_new(capacity: i64) *common.List;
    pub extern fn B_list_base_extend(l: ?*common.List, other: ?*common.List) ?*NoneType;
    pub extern fn B_list_base_imul(l: ?*common.List, n: i64) void;
    pub extern fn B_set_sized(hashable: *common.Hashable, n: usize) *native.set;
    pub extern fn B_set_add(s: *native.set, elem: Word) ?*NoneType;
    pub extern fn B_dictG_new(hashable: *common.Hashable, iterable: ?*common.Iterable, source: Word) *native.dict;
    pub extern fn B_dict_base_setitem(d: *native.dict, key: Word, value: Word) ?*NoneType;

    pub extern var B_bitset_element_error: common.Exception;
    pub extern var B_IteratorD_arrayG_methods: Class;
    pub extern var B_IteratorD_bitarrayG_methods: Class;
    pub extern var B_IteratorD_bitsetG_methods: Class;
    pub extern var B_IteratorD_setG_methods: Class;
    pub extern var B_IteratorD_isetG_methods: Class;
    pub extern var B_IteratorD_idict_keysG_methods: Class;
    pub extern var B_IteratorD_idict_valuesG_methods: Class;
    pub extern var B_IteratorD_idict_itemsG_methods: Class;
    pub extern fn B_ilist_iter_init(it: *ilist.IteratorD_ilist, src: ?*native.ilist) *common.Iterator;
    pub extern fn B_str_iter_init(it: *str_types.IteratorD_str, src: ?*common.Str) *common.Iterator;
    pub extern fn B_bytes_iter_init(it: *str_types.IteratorD_bytes, src: ?*Bytes) *common.Iterator;
    pub extern fn B_bytearray_iter_init(it: *str_types.IteratorD_bytearray, src: ?*native.bytearray) *common.Iterator;
    pub extern fn @"$dictD_U_keys_init"(it: *dict.IteratorD_dict, src: Word) *common.Iterator;
    pub extern fn @"$dictD_U_values_init"(it: *dict.IteratorD_dict_values, src: Word) *common.Iterator;
    pub extern fn @"$dictD_U_items_init"(it: *dict.IteratorD_dict_items, src: Word) *common.Iterator;
    pub extern fn B_iset_iter_start(it: *iset.Iset.Iter, src: ?*native.iset) void;
    pub extern fn B_idict_iter_start(it: *idict.Idict.Iter, src: ?*native.idict) void;
    pub extern fn B_array_index_error(index: i64) noreturn;
    pub extern fn B_bitarray_index_error(index: i64) noreturn;

    pub extern var @"$ContG_methods": function.ContClass;
    pub extern var @"$procG_methods": function.ProcClass;
    pub extern var @"$actionG_methods": function.ActionClass;
    pub extern var @"$mutG_methods": function.MutClass;
    pub extern var @"$pureG_methods": function.PureClass;
    pub extern fn @"$cont_class_init"(cls: *function.ContShared, name: [*:0]u8, shape: *const function.ClosureShape, call: *const fn (*Cont, Word) callconv(.c) R, restore: *const fn (?*Cont, ?*State) callconv(.c) *Cont) void;
    pub extern fn @"$cont_restore"(cls: *const function.ContShared, self: ?*Cont, state: ?*State) *Cont;
    pub extern fn @"$proc0_class_init"(cls: *function.Proc0Shared, name: [*:0]u8, shape: *const function.ClosureShape, call: *const fn (*proc, *Cont) callconv(.c) R, restore: *const fn (?*proc, ?*State) callconv(.c) *proc) void;
    pub extern fn @"$proc0_restore"(cls: *const function.Proc0Shared, self: ?*proc, state: ?*State) *proc;
    pub extern fn @"$action0_class_init"(methods: *function.Action0Class, name: [*:0]u8, asyn: *const fn (*action) callconv(.c) ?*native.Msg, restore: *const ActionRestore) void;
    pub extern fn @"$action1_class_init"(methods: *function.Action1Class, name: [*:0]u8, asyn: *const fn (*action, Word) callconv(.c) ?*native.Msg, restore: *const ActionRestore) void;
    pub extern fn @"$action2_class_init"(methods: *function.Action2Class, name: [*:0]u8, asyn: *const fn (*action, Word, Word) callconv(.c) ?*native.Msg, restore: *const ActionRestore) void;
    pub extern fn @"$action3_class_init"(methods: *function.Action3Class, name: [*:0]u8, asyn: *const fn (*action, Word, Word, Word) callconv(.c) ?*native.Msg, restore: *const ActionRestore) void;
    pub extern fn @"$action_r1_restore"(methods: *const anyopaque, self: ?*action, state: ?*State) *action;
    pub extern fn @"$closure_serialize"(self: Word, layout: *const ClosureLayout, state: ?*State) void;
    pub extern fn @"$closure_deserialize"(self: Word, layout: *const ClosureLayout, state: ?*State) Word;
    pub extern fn @"$CellG_new"(value: Word) *Cell;

    pub extern fn @"$newactor"(size: usize, methods: Word, kind: c_int) ?*ActorHeader;
    pub extern fn @"$ASYNC"(actor: ?*ActorHeader, cont: ?*Cont) ?*native.Msg;
    pub extern fn @"$AFTER"(delay: ?*native.float, cont: ?*Cont) ?*native.Msg;
    pub extern fn @"$AFTER_NOW"(delay: ?*native.float, cont: ?*Cont) ?*native.Msg;
    pub extern fn @"$AWAIT"(cont: ?*Cont, msg: ?*native.Msg) R;
    pub extern fn @"$COMPLETED"(value: Word) ?*native.Msg;
    pub extern fn @"$CONSTCONT"(value: Word, cont: ?*Cont) ?*Cont;
    pub extern fn @"$PUSH_C"(cont: ?*Cont) R;
    pub extern fn @"$POP_C"() ?*Exception;
    pub extern fn @"$DROP_C"() void;
    pub extern fn @"$InstallFinalizer"(actor: ?*anyopaque, finalizer: *const Finalizer) void;
    pub extern fn @"$ConstructionBegin"() ?*ActorHeader;
    pub extern fn @"$ConstructionEnter"(actor: ?*ActorHeader) ?*NoneType;
    pub extern fn @"$ConstructionEnd"(parent: ?*ActorHeader) ?*NoneType;
    pub extern fn @"$ConstructionAbort"(parent: ?*ActorHeader, e: ?*Exception) ?*NoneType;
    pub extern fn @"$ConstructionStartup"(actor: ?*ActorHeader) ?*NoneType;
    pub extern fn B_ActorD___cleanup__(actor: ?*ActorHeader) ?*NoneType;

    pub extern fn @"$RAISE"(e: *common.Exception) noreturn;
    pub extern fn @"$DROP"() void;
    pub extern fn @"$ASSERT"(cond: bool, message: ?*common.Str) Word;
    pub extern fn @"$exceptionShow"(show: ?*common.Show, e: ?*Exception) ?*Exception;
    pub extern fn @"$raiseValueError"(message: ?*common.Str) Word;
    pub extern fn @"$sync_try"(body: *const fn (Word) callconv(.c) c_int, ctx: Word, tag: *c_int) ?*Exception;
    pub extern var @"$SEQG_methods": Class;
    pub extern var @"$BRKG_methods": Class;
    pub extern var @"$CNTG_methods": Class;
    pub extern var @"$RETG_methods": Class;
    pub extern fn @"$SEQG_new"() *SEQ;
    pub extern fn @"$BRKG_new"() *BRK;
    pub extern fn @"$CNTG_new"() *CNT;
    pub extern fn @"$RETG_new"(value: ?*Value) *RET;

    pub extern fn @"$register"(methods: Word) void;
    pub extern fn @"$step_serialize"(x: Word, state: ?*State) void;
    pub extern fn @"$step_deserialize"(state: ?*State) Word;
    pub extern fn @"$val_serialize"(class_id: c_int, value: *anyopaque, state: ?*State) void;
    pub extern fn @"$val_deserialize"(state: ?*State) Word;
    pub extern fn @"$dregister"(obj: Word, state: ?*State) void;

    pub extern fn @"$EqOptG_new"(w: ?*common.Eq) *EqOpt;
    pub extern fn @"$EqTupleG_new"(w: ?*tuple) *EqTuple;
    pub extern fn @"$OrdTupleG_new"(w: ?*tuple) *OrdTuple;
    pub extern fn @"$HashableTupleG_new"(w: ?*tuple) *HashableTuple;
    pub extern fn @"$ShowOptG_new"(w: ?*common.Show) *ShowOpt;
    pub extern fn @"$ShowTupleG_new"(w: ?*tuple) *ShowTuple;
    pub extern fn @"$ShowTupleJoin"(a: ?*common.Show, b: ?*common.Show) ?*common.Show;
    pub extern fn @"$BoolOptG_new"(w: ?*common.Bool) *BoolOpt;
    pub extern fn @"$BoolTupleG_new"() *BoolTuple;
    pub extern fn @"$IdentityActorG_new"() *IdentityActor;
    pub extern var @"$wEqNone": *common.Eq;
    pub extern var @"$wShowNone": *common.Show;
    pub extern var @"$wBoolNone": *common.Bool;
};

const ActionRestore = fn (?*action, ?*State) callconv(.c) *action;
