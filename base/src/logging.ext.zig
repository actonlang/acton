// The parts of logging.act in Zig: the actor that logs a message, and the
// rendering of the data of a message

const common = @import("../builtin/common.zig");
const registration = @import("../builtin/registration.zig");
const slice = @import("../builtin/slice.zig");

const Word = common.Word;
const Class = common.Class;
const Str = common.Str;
const Show = common.Show;
const Tuple = common.Tuple;
const List = common.List;
const NoneType = common.Opaque("struct B_NoneType");
const ListBase = common.Opaque("struct B_list_base");
const DictBase = common.Opaque("struct B_dict_base");

const id = registration.id;

// struct loggingQ_Message in the generated logging.h, which Zig only points to
pub const Message = opaque {
    pub const c_name = "struct loggingQ_Message";

    pub fn _get_actor_id(_: *Message) callconv(.c) i64 {
        return c.get_self().?.globkey;
    }

    pub fn _get_actor_class(_: *Message) callconv(.c) *Str {
        return c.actStrFromCStringCopy(c.unmangle_name(@constCast(c.get_self().?.class.name)));
    }
};

// A C struct that the Zig code only passes pointers to, by its typedef name
fn Box(comptime name: []const u8) type {
    return common.Opaque("struct " ++ name);
}

// struct B_Actor in rts/rts.h, the header of every actor
const Actor = extern struct {
    class: *Class,
    next: ?*Actor,
    msg: Word,
    msg_tail: Word,
    // $Lock
    msg_lock: u8,
    affinity: i64,
    outgoing: Word,
    newborns: Word,
    waitsfor: Word,
    consume_hd: i64,
    catcher: Word,
    globkey: i64,

    pub const c_name = "struct B_Actor";
    pub const c_fields = .{
        .next = "$next",
        .msg = "B_Msg",
        .msg_tail = "B_Msg_tail",
        .msg_lock = "B_Msg_lock",
        .affinity = "$affinity",
        .outgoing = "$outgoing",
        .newborns = "$newborns",
        .waitsfor = "$waitsfor",
        .consume_hd = "$consume_hd",
        .catcher = "$catcher",
        .globkey = "$globkey",
    };
};

pub const c = struct {
    pub extern fn get_self() ?*Actor;
    pub extern fn unmangle_name(input: ?[*:0]u8) ?[*:0]u8;
    pub extern fn actStrFromCStringCopy(str: ?[*:0]const u8) *Str;
    pub extern const B_None_str: *Str;
    pub extern var B_ShowD_strG_witness: *Box("B_ShowD_str");
    pub extern fn B_valueD___repr__(value: *Box("B_value")) *Str;
    pub extern fn B_int_repr(self: *Box("B_int")) *Str;
    pub extern fn B_i32_repr(self: *Box("B_i32")) *Str;
    pub extern fn B_i16_repr(self: *Box("B_i16")) *Str;
    pub extern fn B_i8_repr(self: *Box("B_i8")) *Str;
    pub extern fn B_u64_repr(self: *Box("B_u64")) *Str;
    pub extern fn B_u32_repr(self: *Box("B_u32")) *Str;
    pub extern fn B_u16_repr(self: *Box("B_u16")) *Str;
    pub extern fn B_u8_repr(self: *Box("B_u8")) *Str;
    pub extern fn B_u1_repr(self: *Box("B_u1")) *Str;
    pub extern fn B_bigint_repr(self: *Box("B_bigint")) *Str;
    pub extern fn B_float_repr(self: *Box("B_float")) *Str;
    pub extern fn B_bool_repr(self: *Box("B_bool")) *Str;
    pub extern fn B_complex_repr(self: *Box("B_complex")) *Str;
    pub extern fn B_cptr_repr(self: *Box("B_cptr")) *Str;
    pub extern fn B_str_repr(self: *Str) *Str;
    pub extern fn B_bytes_repr(self: *Box("B_bytes")) *Str;
    pub extern fn B_bytearray_repr(self: *Box("B_bytearray")) *Str;
    pub extern fn B_range_repr(self: *Box("B_range")) *Str;
    pub extern fn B_slice_repr(self: *Box("B_slice")) *Str;
    pub extern fn B_bitarray_repr(self: *Box("B_bitarray")) *Str;
    pub extern fn B_bitset_repr(self: *Box("B_bitset")) *Str;
    pub extern fn B_list_base_str(self: *ListBase, elements: *Show) *Str;
    pub extern fn B_ilist_str(self: *Box("B_ilist"), elements: *Show) *Str;
    pub extern fn B_dict_base_str(self: *DictBase, keys: *Show, values: *Show) *Str;
    pub extern fn B_idict_str(self: *Box("B_idict"), keys: *Show, values: *Show) *Str;
    pub extern fn B_set_str(self: *Box("B_set"), elements: *Show) *Str;
    pub extern fn B_iset_str(self: *Box("B_iset"), elements: *Show) *Str;
    pub extern fn B_array_str(self: *Box("B_array"), elements: ?*Show) *Str;
    pub extern fn B_listD_new(capacity: i64) *List;
    pub extern fn B_list_base_append(list: *ListBase, elem: Word) ?*NoneType;
    pub extern fn B_strD_join_par(lpar: c_char, elems: *List, rpar: c_char) *Str;
};

fn extInit() callconv(.c) void {}

// Structured logging takes values whose Show evidence the type of the data
// erases. This witness knows the representations of the builtins, and any
// other value, also of a class with a Show extension of its own, gets the
// default representation of value. The containers that render the data use
// the witness while they run and never keep it.
const ShowClass = @typeInfo(@FieldType(Show, "class")).pointer.child;
var show_class: ShowClass = .{
    .class = .{ .name = "logging builtin rendering", .descriptor = common.descriptor(Show) },
    .__init__ = null,
    .__serialize__ = null,
    .__deserialize__ = null,
    .method = .{ .__str__ = repr, .__repr__ = repr },
};
var show: Show = .{ .class = &show_class };

fn repr(witness: *Show, value: Word) callconv(.c) *Str {
    const v = value orelse return c.B_None_str;
    const class: *const *const Class = @ptrCast(@alignCast(v));
    return switch (class.*.class_id) {
        id("INT_ID"), id("I64_ID") => c.B_int_repr(@ptrCast(v)),
        id("I32_ID") => c.B_i32_repr(@ptrCast(v)),
        id("I16_ID") => c.B_i16_repr(@ptrCast(v)),
        id("I8_ID") => c.B_i8_repr(@ptrCast(v)),
        id("U64_ID") => c.B_u64_repr(@ptrCast(v)),
        id("U32_ID") => c.B_u32_repr(@ptrCast(v)),
        id("U16_ID") => c.B_u16_repr(@ptrCast(v)),
        id("U8_ID") => c.B_u8_repr(@ptrCast(v)),
        id("U1_ID") => c.B_u1_repr(@ptrCast(v)),
        id("BIGINT_ID") => c.B_bigint_repr(@ptrCast(v)),
        id("FLOAT_ID") => c.B_float_repr(@ptrCast(v)),
        id("BOOL_ID") => c.B_bool_repr(@ptrCast(v)),
        id("COMPLEX_ID") => c.B_complex_repr(@ptrCast(v)),
        id("CPTR_ID") => c.B_cptr_repr(@ptrCast(v)),
        id("STR_ID") => c.B_str_repr(@ptrCast(@alignCast(v))),
        id("BYTES_ID") => c.B_bytes_repr(@ptrCast(v)),
        id("BYTEARRAY_ID") => c.B_bytearray_repr(@ptrCast(v)),
        id("RANGE_ID") => c.B_range_repr(@ptrCast(v)),
        slice.serial_id => c.B_slice_repr(@ptrCast(v)),
        id("BITARRAY_ID") => c.B_bitarray_repr(@ptrCast(v)),
        id("BITSET_ID") => c.B_bitset_repr(@ptrCast(v)),
        id("LIST_ID") => c.B_list_base_str(@ptrCast(v), witness),
        id("ILIST_ID") => c.B_ilist_str(@ptrCast(v), witness),
        id("DICT_ID") => c.B_dict_base_str(@ptrCast(v), witness, witness),
        id("IDICT_ID") => c.B_idict_str(@ptrCast(v), witness, witness),
        id("SET_ID") => c.B_set_str(@ptrCast(v), witness),
        id("ISET_ID") => c.B_iset_str(@ptrCast(v), witness),
        id("ARRAY_ID") => c.B_array_str(@ptrCast(v), null),
        id("TUPLE_ID") => tupleRepr(witness, @ptrCast(@alignCast(v))),
        else => c.B_valueD___repr__(@ptrCast(v)),
    };
}

fn tupleRepr(witness: *Show, tuple: *Tuple) *Str {
    const n: usize = @intCast(tuple.size);
    const parts = c.B_listD_new(@intCast(n));
    for (tuple.components()[0..n]) |x| _ = c.B_list_base_append(@ptrCast(parts), repr(witness, x));
    return c.B_strD_join_par('(', parts, ')');
}

pub fn format_data(data: *Box("B_dict")) callconv(.c) *Str {
    return c.B_dict_base_str(@ptrCast(data), @ptrCast(@alignCast(c.B_ShowD_strG_witness)), &show);
}

pub const c_exports = .{
    .{ "loggingQ___ext_init__", &extInit },
    .{ "loggingQ_MessageD__get_actor_id", &Message._get_actor_id },
    .{ "loggingQ_MessageD__get_actor_class", &Message._get_actor_class },
    .{ "loggingQ_format_data", &format_data },
};

comptime {
    common.exportAll(@This());
}
