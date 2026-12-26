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

const common = @import("common.zig");

const Word = common.Word;
const Class = common.Class;
const List = common.List;
const ListBase = common.Opaque("struct B_list_base");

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

// What this file uses of C
pub const c = struct {
    pub extern fn B_listD_new(capacity: i64) *List;
    pub extern fn B_list_base_append(list: *ListBase, elem: Word) ?*NoneType;
    pub extern fn B_dict_register_tables() void;
    pub extern fn B_set_register_tables() void;
    pub extern fn B_flatdict_register_tables() void;
};

// Descriptors ////////////////////////////////////////////////////////////////

// Mirrors of the objects of the classes that C defines in base/builtin, from
// whose fields registerBuiltin gives each class its descriptor. The class
// structs that Zig defines carry theirs from the start, and the module
// initialization of __builtin__ describes the generated ones.

// An object of its class alone
fn Bare(comptime name: []const u8) type {
    return extern struct {
        class: *const anyopaque,

        pub const c_name = name;
    };
}

// An object of its class and one pointer, the C member field
fn OnePointer(comptime name: []const u8, comptime field: []const u8) type {
    return extern struct {
        class: *const anyopaque,
        pointer: ?*anyopaque,

        pub const c_name = name;
        pub const c_fields = .{ .pointer = field };
    };
}

pub const NoneType = Bare("struct B_NoneType");
pub const Cell = OnePointer("struct $Cell", "cell");
pub const HashableWord = Bare("struct B_HashableD_WORD");
pub const Cont = Bare("struct $Cont");
pub const Proc = Bare("struct $proc");
pub const Action = Bare("struct $action");
pub const Mut = Bare("struct $mut");
pub const Pure = Bare("struct $pure");
pub const Eq = Bare("struct B_Eq");
pub const Show = Bare("struct B_Show");
pub const Bool = Bare("struct B_Bool");
pub const EqOpt = OnePointer("struct $EqOpt", "W_Eq$A");
pub const EqTuple = OnePointer("struct $EqTuple", "W_Eq");
pub const OrdTuple = OnePointer("struct $OrdTuple", "W_Ord");
pub const HashableTuple = OnePointer("struct $HashableTuple", "W_Hashable");
pub const ShowOpt = OnePointer("struct $ShowOpt", "W_Show");
pub const BoolOpt = OnePointer("struct $BoolOpt", "W_Bool");
pub const ShowTuple = OnePointer("struct $ShowTuple", "W_Show");
pub const BoolTuple = Bare("struct $BoolTuple");
pub const IdentityActor = Bare("struct $IdentityActor");

// The components that follow size are no member of the C struct
pub const Tuple = extern struct {
    class: *const anyopaque,
    size: c_int,

    pub const c_name = "struct B_tuple";
};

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

pub const ListIterator = extern struct {
    class: *const anyopaque,
    src: ?*anyopaque,
    data: ?*anyopaque,
    nxt: i64,

    pub const c_name = "struct B_IteratorD_list";
};

pub const IlistIterator = extern struct {
    class: *const anyopaque,
    src: ?*anyopaque,
    nxt: i64,
    run_end: i64,
    base: usize,

    pub const c_name = "struct B_IteratorD_ilist";
};

// The iterators of the keys, values and items of a dict
pub const DictIterator = extern struct {
    class: *const anyopaque,
    src: ?*anyopaque,
    data: ?*anyopaque,
    nxt: c_int,

    pub const c_name = .{ "struct B_IteratorD_dict", "struct B_IteratorD_dict_values", "struct B_IteratorD_dict_items" };
};

// The iterators of an idict, of its keys, values and items, and of an iset
pub const TreeIterator = extern struct {
    class: *const anyopaque,
    src: ?*anyopaque,
    nxt: i64,
    end: i64,
    run_end: i64,
    base: usize,
    leaf: usize,

    pub const c_name = .{ "struct B_IteratorD_idict", "struct B_IteratorD_iset" };
};

pub const FlatdictIterator = extern struct {
    class: *const anyopaque,
    source: ?*anyopaque,
    cursor: usize,
    // enum B_flatdict_iter_kind
    kind: c_uint,

    pub const c_name = "B_flatdict_iter";
};

pub const SetIterator = extern struct {
    class: *const anyopaque,
    src: ?*anyopaque,
    nxt: u64,

    pub const c_name = "struct B_IteratorD_set";
};

// The iterators of array and bitarray
pub const ArrayIterator = extern struct {
    class: *const anyopaque,
    src: ?*anyopaque,
    next: i64,

    pub const c_name = .{ "struct B_IteratorD_array", "struct B_IteratorD_bitarray" };
};

pub const BitsetIterator = extern struct {
    class: *const anyopaque,
    src: ?*anyopaque,
    next: u64,

    pub const c_name = "struct B_IteratorD_bitset";
};

// The class structs that registerBuiltin describes, by name, with the
// mirrors of their objects
const described = .{
    .{ "B_NoneTypeG_methods", NoneType },
    .{ "$CellG_methods", Cell },
    .{ "B_tupleG_methods", Tuple },
    .{ "B_IteratorD_strG_methods", StrIterator },
    .{ "B_IteratorD_bytearrayG_methods", BytearrayIterator },
    .{ "B_IteratorD_bytesG_methods", StrIterator },
    .{ "B_IteratorD_listG_methods", ListIterator },
    .{ "B_IteratorD_ilistG_methods", IlistIterator },
    .{ "B_IteratorD_dictG_methods", DictIterator },
    .{ "B_IteratorD_dict_valuesG_methods", DictIterator },
    .{ "B_IteratorD_dict_itemsG_methods", DictIterator },
    .{ "B_IteratorD_idict_keysG_methods", TreeIterator },
    .{ "B_IteratorD_idict_valuesG_methods", TreeIterator },
    .{ "B_IteratorD_idict_itemsG_methods", TreeIterator },
    .{ "B_flatdict_iterator_methods", FlatdictIterator },
    .{ "B_IteratorD_setG_methods", SetIterator },
    .{ "B_IteratorD_isetG_methods", TreeIterator },
    .{ "B_IteratorD_arrayG_methods", ArrayIterator },
    .{ "B_IteratorD_bitarrayG_methods", ArrayIterator },
    .{ "B_IteratorD_bitsetG_methods", BitsetIterator },
    .{ "B_HashableD_WORDG_methods", HashableWord },
    .{ "$ContG_methods", Cont },
    .{ "$procG_methods", Proc },
    .{ "$actionG_methods", Action },
    .{ "$mutG_methods", Mut },
    .{ "$pureG_methods", Pure },
    .{ "$EqOptG_methods", EqOpt },
    .{ "$EqTupleG_methods", EqTuple },
    .{ "$OrdTupleG_methods", OrdTuple },
    .{ "$HashableTupleG_methods", HashableTuple },
    .{ "$wEqNoneG_class", Eq },
    .{ "$ShowOptG_methods", ShowOpt },
    .{ "$BoolOptG_methods", BoolOpt },
    .{ "$ShowTupleG_methods", ShowTuple },
    .{ "$BoolTupleG_methods", BoolTuple },
    .{ "$wShowNoneG_class", Show },
    .{ "$wBoolNoneG_class", Bool },
    .{ "$IdentityActorG_methods", IdentityActor },
};

// Gives each class of described that has no descriptor yet the one of its
// mirror
fn describeClasses() void {
    inline for (described) |d| {
        const class = @extern(*Class, .{ .name = d[0] });
        if (class.descriptor == 0) class.descriptor = comptime common.descriptor(d[1]);
    }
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
fn register(methods: Word) callconv(.c) void {
    _ = c.B_list_base_append(@ptrCast(table()), methods);
    classOf(methods).class_id = @intCast(table().length - 1);
}

// Makes the table and registers the classes of base, which must come before
// any other registration. Unlike the classes of the RTS, which register_rts
// in rts/rts.c registers, they let base serialize without the RTS.
fn registerBuiltin() callconv(.c) void {
    // Room for as many registered classes as fixed ones before the table grows
    G_methods = c.B_listD_new(2 * preassigned);
    c.B_dict_register_tables();
    c.B_set_register_tables();
    c.B_flatdict_register_tables();
    describeClasses();
    @memset(table().data.?[0..preassigned], null);
    table().length = preassigned;
    inline for (fixed) |f| registerForce(f[1], @extern(*anyopaque, .{ .name = f[2] }));
}

// Whether the class of id sub_id is that of id ancestor_id or a subclass of it
fn issubtype(sub_id: c_int, ancestor_id: c_int) callconv(.c) bool {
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
    common.exportAll(c_exports);
}
