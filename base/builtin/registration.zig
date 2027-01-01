// Class ids: the number of the class of an object, which serialization stores
// with the state of the object, and the table of the class structs by number,
// in which deserialization finds the class again, and with it the
// __deserialize__ of the object. The classes of base and the RTS have fixed
// numbers, which make dumps of serialized state easier to read. Any other
// class gets the next free number when it registers, so a program reads what
// it wrote only if it registers the same classes in the same order, as the
// same program does.
//
// registration.h is what C sees: the fixed numbers, the macros that read the
// table and the declarations of what this file exports. ../c_checks.zig
// checks them against the Zig code.

const std = @import("std");
const common = @import("common.zig");
const int = @import("int.zig");
const str = @import("str.zig");

const Word = common.Word;
const Class = common.Class;
const List = common.List;

// The number of fixed class ids, which the table holds from the start.
// Registered classes follow them.
const preassigned = 95;

// The classes of base with fixed ids, by the names of their ids in
// registration.h and of their class structs, in the order of their
// registration: INT_ID and I64_ID both name int, which keeps the last.
// The RTS registers its own (register_rts in rts/rts.c).
const fixed = .{
    .{ "NONE_ID", 0, "B_NoneTypeG_methods" },
    .{ "INT_ID", 2, "B_intG_methods" },
    .{ "FLOAT_ID", 3, "B_floatG_methods" },
    .{ "COMPLEX_ID", 4, "B_complexG_methods" },
    .{ "BOOL_ID", 5, "B_boolG_methods" },
    .{ "STR_ID", 6, "B_strG_methods" },
    .{ "LIST_ID", 7, "B_listG_methods" },
    .{ "ILIST_ID", 71, "B_ilistG_methods" },
    .{ "ARRAY_ID", 73, "B_arrayG_methods" },
    .{ "BITARRAY_ID", 74, "B_bitarrayG_methods" },
    .{ "BITSET_ID", 75, "B_bitsetG_methods" },
    .{ "DICT_ID", 8, "B_dictG_methods" },
    .{ "FLATDICT_ID", 86, "B_flatdictG_methods" },
    .{ "FLATDICTITERATOR_ID", 87, "B_flatdict_iterator_methods" },
    .{ "IDICT_ID", 72, "B_idictG_methods" },
    .{ "SET_ID", 9, "B_setG_methods" },
    .{ "ISET_ID", 70, "B_isetG_methods" },
    .{ "RANGE_ID", 10, "B_rangeG_methods" },
    .{ "TUPLE_ID", 11, "B_tupleG_methods" },
    .{ "BYTEARRAY_ID", 12, "B_bytearrayG_methods" },
    .{ "BYTES_ID", 13, "B_bytesG_methods" },
    .{ "SLICE_ID", 18, "B_sliceG_methods" },
    .{ "STRITERATOR_ID", 22, "B_IteratorD_strG_methods" },
    .{ "BYTESITERATOR_ID", 93, "B_IteratorD_bytesG_methods" },
    .{ "BYTEARRAYITERATOR_ID", 94, "B_IteratorD_bytearrayG_methods" },
    .{ "LISTITERATOR_ID", 23, "B_IteratorD_listG_methods" },
    .{ "ILISTITERATOR_ID", 88, "B_IteratorD_ilistG_methods" },
    .{ "DICTITERATOR_ID", 24, "B_IteratorD_dictG_methods" },
    .{ "VALUESITERATOR_ID", 25, "B_IteratorD_dict_valuesG_methods" },
    .{ "ITEMSITERATOR_ID", 26, "B_IteratorD_dict_itemsG_methods" },
    .{ "IDICTKEYSITERATOR_ID", 89, "B_IteratorD_idict_keysG_methods" },
    .{ "IDICTVALUESITERATOR_ID", 90, "B_IteratorD_idict_valuesG_methods" },
    .{ "IDICTITEMSITERATOR_ID", 91, "B_IteratorD_idict_itemsG_methods" },
    .{ "SETITERATOR_ID", 27, "B_IteratorD_setG_methods" },
    .{ "ISETITERATOR_ID", 92, "B_IteratorD_isetG_methods" },
    .{ "BITARRAYITERATOR_ID", 76, "B_IteratorD_bitarrayG_methods" },
    .{ "BITSETITERATOR_ID", 77, "B_IteratorD_bitsetG_methods" },
    .{ "ARRAYITERATOR_ID", 78, "B_IteratorD_arrayG_methods" },
    .{ "BASEEXCEPTION_ID", 33, "B_BaseExceptionG_methods" },
    .{ "SYSTEMEXIT_ID", 34, "B_SystemExitG_methods" },
    .{ "KEYBOARDINTERRUPT_ID", 35, "B_KeyboardInterruptG_methods" },
    .{ "EXCEPTION_ID", 36, "B_ExceptionG_methods" },
    .{ "ASSERTIONERROR_ID", 37, "B_AssertionErrorG_methods" },
    .{ "LOOKUPERROR_ID", 38, "B_LookupErrorG_methods" },
    .{ "INDEXERROR_ID", 39, "B_IndexErrorG_methods" },
    .{ "KEYERROR_ID", 40, "B_KeyErrorG_methods" },
    .{ "MEMORYERROR_ID", 41, "B_MemoryErrorG_methods" },
    .{ "OSERROR_ID", 42, "B_OSErrorG_methods" },
    .{ "RUNTIMEERROR_ID", 43, "B_RuntimeErrorG_methods" },
    .{ "NOTIMPLEMENTEDERROR_ID", 44, "B_NotImplementedErrorG_methods" },
    .{ "VALUEERROR_ID", 45, "B_ValueErrorG_methods" },
    .{ "SEQ_ID", 50, "$SEQG_methods" },
    .{ "BRK_ID", 51, "$BRKG_methods" },
    .{ "CNT_ID", 52, "$CNTG_methods" },
    .{ "RET_ID", 53, "$RETG_methods" },
    .{ "I8_ID", 54, "B_i8G_methods" },
    .{ "I16_ID", 55, "B_i16G_methods" },
    .{ "I32_ID", 56, "B_i32G_methods" },
    .{ "I64_ID", 57, "B_intG_methods" },
    .{ "U1_ID", 58, "B_u1G_methods" },
    .{ "U8_ID", 59, "B_u8G_methods" },
    .{ "U16_ID", 60, "B_u16G_methods" },
    .{ "U32_ID", 61, "B_u32G_methods" },
    .{ "U64_ID", 62, "B_u64G_methods" },
    .{ "BIGINT_ID", 63, "B_bigintG_methods" },
    .{ "CPTR_ID", 85, "B_cptrG_methods" },
    .{ "EQOPT_ID", 64, "$EqOptG_methods" },
    .{ "EQTUPLE_ID", 65, "$EqTupleG_methods" },
    .{ "ORDTUPLE_ID", 66, "$OrdTupleG_methods" },
    .{ "HASHABLETUPLE_ID", 67, "$HashableTupleG_methods" },
    .{ "WEQNONE_ID", 68, "$wEqNoneG_class" },
    .{ "IDENTITYACTOR_ID", 69, "$IdentityActorG_methods" },
    .{ "SHOWOPT_ID", 79, "$ShowOptG_methods" },
    .{ "BOOLOPT_ID", 80, "$BoolOptG_methods" },
    .{ "SHOWTUPLE_ID", 81, "$ShowTupleG_methods" },
    .{ "BOOLTUPLE_ID", 82, "$BoolTupleG_methods" },
    .{ "WSHOWNONE_ID", 83, "$wShowNoneG_class" },
    .{ "WBOOLNONE_ID", 84, "$wBoolNoneG_class" },
};

// The values of C constants: c_checks.zig reads the name and the number of
// each entry
pub const c_values = fixed ++ .{.{ "PREASSIGNED", preassigned }};

// The fixed class id of name, such as BOOL_ID
pub fn id(comptime name: []const u8) c_int {
    @setEvalBranchQuota(100_000);
    inline for (fixed) |f| if (comptime std.mem.eql(u8, f[0], name)) return f[1];
    @compileError("no fixed class id " ++ name);
}

// What this file uses of C
pub const c = struct {
    pub extern fn B_dict_register_tables() void;
    pub extern fn B_set_register_tables() void;
    pub extern fn B_flatdict_register_tables() void;
};

// Descriptors ////////////////////////////////////////////////////////////////

// The class structs whose objects the Zig of base has the struct of, but whose
// table is generated or in C, get their descriptors here. Those that the Zig of
// base defines carry theirs from the start, and the module initialization of
// __builtin__ describes the classes that are written in Acton.

// The iterators of str and bytes
pub const StrIterator = extern struct {
    class: *const anyopaque,
    src: ?*anyopaque,
    nxt: i64,
    leaf_end: i64,
    base: usize,

    pub const c_name = .{ "struct B_IteratorD_str", "struct B_IteratorD_bytes" };
};

pub const BytearrayIterator = extern struct {
    class: *const anyopaque,
    src: ?*anyopaque,
    nxt: i64,

    pub const c_name = "struct B_IteratorD_bytearray";
};

// The class structs that registerBuiltin describes, by name, with the structs
// of their objects
const described = .{
    .{ "B_ActorG_methods", common.Actor },
    .{ "B_MsgG_methods", common.Msg },
    .{ "B_bigintG_methods", @import("bigint.zig").Bigint },
    .{ "B_complexG_methods", @import("complex.zig").Complex },
    .{ "B_floatG_methods", @import("float.zig").Float },
    .{ "B_boolG_methods", @import("bool.zig").Bool },
    .{ "B_cptrG_methods", @import("cptr.zig").Cptr },
    .{ "B_sliceG_methods", @import("slice.zig").Slice },
    .{ "B_rangeG_methods", @import("range.zig").Range },
    .{ "B_strG_methods", str.Children(str.Str) },
    .{ "B_bytesG_methods", str.Children(str.Bytes) },
    .{ "B_bytearrayG_methods", str.Bytearray },
    .{ "B_hasherG_methods", @import("hasher.zig").Hasher },
    .{ "B_listG_methods", common.List },
    .{ "B_ilistG_methods", @import("ilist.zig").Ilist },
    .{ "B_dictG_methods", @import("dict.zig").Dict },
    .{ "B_idictG_methods", @import("idict.zig").Idict },
    .{ "B_flatdictG_methods", @import("flatdict.zig").Flatdict },
    .{ "B_setG_methods", @import("set.zig").Set },
    .{ "B_isetG_methods", @import("iset.zig").Iset },
    .{ "B_arrayG_methods", @import("array.zig").Array },
    .{ "B_bitarrayG_methods", @import("bitarray.zig").Bitarray },
    .{ "B_bitsetG_methods", @import("bitset.zig").Bitset },
    .{ "B_IteratorD_strG_methods", StrIterator },
    .{ "B_IteratorD_bytearrayG_methods", BytearrayIterator },
    .{ "B_IteratorD_bytesG_methods", StrIterator },
};

// Gives each class of described its descriptor, and the fixed-width ints the one
// of an object without a pointer
fn describeClasses() void {
    inline for (described) |d| @extern(*Class, .{ .name = d[0] }).descriptor = comptime common.descriptor(d[1]);
    inline for (int.types) |t| @extern(*Class, .{ .name = "B_" ++ t.name ++ "G_methods" }).descriptor = common.no_pointers;
}

// Class ids ///////////////////////////////////////////////////////////////////

// The class structs by class id, which $GET_METHODS in registration.h reads
var G_methods: ?*List = null;

fn table() *List {
    return G_methods.?;
}

fn classOf(methods: Word) *Class {
    return @ptrCast(@alignCast(methods));
}

// Registers the class struct methods under class_id, a fixed id, for which
// the table has room
fn registerForce(class_id: c_int, methods: Word) callconv(.c) void {
    table().data.?[@intCast(class_id)] = methods;
    classOf(methods).class_id = class_id;
}

// Registers the class struct methods under the next free id
pub fn register(methods: Word) callconv(.c) void {
    table().append(methods);
    classOf(methods).class_id = @intCast(table().length - 1);
}

// Makes the table and registers the classes of base, which must come before
// any other registration. Unlike the classes of the RTS, which register_rts
// in rts/rts.c registers, they let base serialize without the RTS.
fn registerBuiltin() callconv(.c) void {
    describeClasses();
    // Room for as many registered classes as fixed ones before the table grows
    G_methods = List.sized(2 * preassigned);
    c.B_dict_register_tables();
    c.B_set_register_tables();
    c.B_flatdict_register_tables();
    @memset(table().data.?[0..preassigned], null);
    table().length = preassigned;
    inline for (fixed) |f| registerForce(f[1], @extern(*anyopaque, .{ .name = f[2] }));
}

// The class struct of class_id, $GET_METHODS in registration.h
pub fn methodsOf(class_id: c_int) *anyopaque {
    return table().data.?[@intCast(class_id)].?;
}

// Whether the class of id sub_id is that of id ancestor_id or a subclass of it
pub fn issubtype(sub_id: c_int, ancestor_id: c_int) callconv(.c) bool {
    if (sub_id == ancestor_id) return true;
    var class = classOf(table().data.?[@intCast(sub_id)]).superclass;
    while (class) |s| : (class = s.superclass) {
        if (s.class_id == ancestor_id) return true;
    }
    return false;
}

// What this file exports
pub const c_exports = .{
    .{ "G_methods", &G_methods },
    .{ "$register_force", &registerForce },
    .{ "$register", &register },
    .{ "$register_builtin", &registerBuiltin },
    .{ "issubtype", &issubtype },
};

comptime {
    common.exportAll(@This());
}
