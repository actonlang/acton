// The witnesses of base that exist from the start: each object stands for
// the witness that __init__ of its class would build, with every witness
// that object holds, so that the generated code and C need not build them.
// The compiler gives most of them to boxed code by the names of their
// pointers, B_..G_witness, which staticWitnesses.h declares.
//
// An extension written in __builtin__.act, such as EnvRandom(Random), gets
// its class from the compiler and its object here.

const common = @import("common.zig");

// A witness object of the C struct name: its class, which is name ++
// "G_methods", and the n witnesses that it holds, in the order of the C
// fields. The compiler chooses the names of those fields, some with a
// number, so the checks compare the size of the struct, which counts them.
fn Witness(comptime name: []const u8, comptime n: usize) type {
    return extern struct {
        class: *const anyopaque,
        w: [n]*const anyopaque,

        pub const c_type = "struct " ++ name;

        pub fn of(w: [n]*const anyopaque) @This() {
            return .{ .class = @extern(*const anyopaque, .{ .name = name ++ "G_methods" }), .w = w };
        }
    };
}

// The witness structs
pub const B_ShowD_int = Witness("B_ShowD_int", 0);
pub const B_BoolD_int = Witness("B_BoolD_int", 0);
pub const B_ShowD_i32 = Witness("B_ShowD_i32", 0);
pub const B_BoolD_i32 = Witness("B_BoolD_i32", 0);
pub const B_ShowD_i16 = Witness("B_ShowD_i16", 0);
pub const B_BoolD_i16 = Witness("B_BoolD_i16", 0);
pub const B_ShowD_i8 = Witness("B_ShowD_i8", 0);
pub const B_BoolD_i8 = Witness("B_BoolD_i8", 0);
pub const B_ShowD_u64 = Witness("B_ShowD_u64", 0);
pub const B_BoolD_u64 = Witness("B_BoolD_u64", 0);
pub const B_ShowD_u32 = Witness("B_ShowD_u32", 0);
pub const B_BoolD_u32 = Witness("B_BoolD_u32", 0);
pub const B_ShowD_u16 = Witness("B_ShowD_u16", 0);
pub const B_BoolD_u16 = Witness("B_BoolD_u16", 0);
pub const B_ShowD_u8 = Witness("B_ShowD_u8", 0);
pub const B_BoolD_u8 = Witness("B_BoolD_u8", 0);
pub const B_ShowD_u1 = Witness("B_ShowD_u1", 0);
pub const B_BoolD_u1 = Witness("B_BoolD_u1", 0);
pub const B_ShowD_bigint = Witness("B_ShowD_bigint", 0);
pub const B_BoolD_bigint = Witness("B_BoolD_bigint", 0);
pub const B_ShowD_float = Witness("B_ShowD_float", 0);
pub const B_BoolD_float = Witness("B_BoolD_float", 0);
pub const B_ShowD_bool = Witness("B_ShowD_bool", 0);
pub const B_BoolD_bool = Witness("B_BoolD_bool", 0);
pub const B_ShowD_complex = Witness("B_ShowD_complex", 0);
pub const B_BoolD_complex = Witness("B_BoolD_complex", 0);
pub const B_ShowD_cptr = Witness("B_ShowD_cptr", 0);
pub const B_ShowD_slice = Witness("B_ShowD_slice", 0);
pub const B_BoolD_slice = Witness("B_BoolD_slice", 0);
pub const B_ShowD_range = Witness("B_ShowD_range", 0);
pub const B_BoolD_range = Witness("B_BoolD_range", 0);
pub const B_ShowD_hasher = Witness("B_ShowD_hasher", 0);
pub const B_BoolD_hasher = Witness("B_BoolD_hasher", 0);
pub const B_ShowD_bitarray = Witness("B_ShowD_bitarray", 0);
pub const B_BoolD_bitarray = Witness("B_BoolD_bitarray", 0);
pub const B_ShowD_bitset = Witness("B_ShowD_bitset", 0);
pub const B_BoolD_bitset = Witness("B_BoolD_bitset", 0);
pub const B_ShowD_str = Witness("B_ShowD_str", 0);
pub const B_BoolD_str = Witness("B_BoolD_str", 0);
pub const B_ShowD_bytes = Witness("B_ShowD_bytes", 0);
pub const B_BoolD_bytes = Witness("B_BoolD_bytes", 0);
pub const B_ShowD_bytearray = Witness("B_ShowD_bytearray", 0);
pub const B_BoolD_bytearray = Witness("B_BoolD_bytearray", 0);
pub const B_BoolD_list = Witness("B_BoolD_list", 0);
pub const B_BoolD_ilist = Witness("B_BoolD_ilist", 0);
pub const B_ShowD_BaseException = Witness("B_ShowD_BaseException", 0);
pub const B_ShowD_Exception = Witness("B_ShowD_Exception", 0);
pub const B_ShowD_IndexError = Witness("B_ShowD_IndexError", 0);
pub const B_ShowD_KeyError = Witness("B_ShowD_KeyError", 0);
pub const B_ShowD_FileNotFoundError = Witness("B_ShowD_FileNotFoundError", 0);
pub const B_ShowD_value = Witness("B_ShowD_value", 0);
pub const B_BoolD_value = Witness("B_BoolD_value", 0);
pub const B_ShowD_object = Witness("B_ShowD_object", 0);
pub const B_BoolD_object = Witness("B_BoolD_object", 0);
pub const B_HashableD_bytes = Witness("B_HashableD_bytes", 0);
pub const B_TimesD_bytes = Witness("B_TimesD_bytes", 0);
pub const B_ContainerD_bytes = Witness("B_ContainerD_bytes", 1);
pub const B_ISliceableD_bytes = Witness("B_ISliceableD_bytes", 2);
pub const B_OrdD_bytes = Witness("B_OrdD_bytes", 0);
pub const B_ContainerD_bytearray = Witness("B_ContainerD_bytearray", 3);
pub const B_TimesD_SequenceD_bytearray = Witness("B_TimesD_SequenceD_bytearray", 2);
pub const B_CollectionD_SequenceD_bytearray = Witness("B_CollectionD_SequenceD_bytearray", 2);
pub const B_IndexedD_SliceableD_SequenceD_bytearray = Witness("B_IndexedD_SliceableD_SequenceD_bytearray", 8);
pub const B_SliceableD_SequenceD_bytearray = Witness("B_SliceableD_SequenceD_bytearray", 4);
pub const B_SequenceD_bytearray = Witness("B_SequenceD_bytearray", 5);
pub const B_OrdD_bytearray = Witness("B_OrdD_bytearray", 0);
pub const B_HashableD_str = Witness("B_HashableD_str", 0);
pub const B_TimesD_str = Witness("B_TimesD_str", 0);
pub const B_ISliceableD_str = Witness("B_ISliceableD_str", 2);
pub const B_ContainerD_str = Witness("B_ContainerD_str", 1);
pub const B_OrdD_str = Witness("B_OrdD_str", 0);
pub const B_IterableD_Iterator = Witness("B_IterableD_Iterator", 0);
pub const B_TimesD_SequenceD_list = Witness("B_TimesD_SequenceD_list", 2);
pub const B_CollectionD_SequenceD_list = Witness("B_CollectionD_SequenceD_list", 2);
pub const B_IndexedD_SliceableD_SequenceD_list = Witness("B_IndexedD_SliceableD_SequenceD_list", 8);
pub const B_SliceableD_SequenceD_list = Witness("B_SliceableD_SequenceD_list", 4);
pub const B_SequenceD_list = Witness("B_SequenceD_list", 5);
pub const B_FreezeD_list = Witness("B_FreezeD_list", 0);
pub const B_TimesD_ISequenceD_ilist = Witness("B_TimesD_ISequenceD_ilist", 1);
pub const B_CollectionD_ISequenceD_ilist = Witness("B_CollectionD_ISequenceD_ilist", 1);
pub const B_ISequenceD_ilist = Witness("B_ISequenceD_ilist", 4);
pub const B_HashableD_complex = Witness("B_HashableD_complex", 0);
pub const B_EqD_complex = Witness("B_EqD_complex", 0);
pub const B_EqD_cptr = Witness("B_EqD_cptr", 0);
pub const B_DivD_complex = Witness("B_DivD_complex", 0);
pub const B_MinusD_NumberD_complex = Witness("B_MinusD_NumberD_complex", 1);
pub const B_NumberD_complex = Witness("B_NumberD_complex", 1);
pub const B_HashableD_float = Witness("B_HashableD_float", 0);
pub const B_ArrayElementD_float = Witness("B_ArrayElementD_float", 0);
pub const B_OrdD_float = Witness("B_OrdD_float", 0);
pub const B_DivD_float = Witness("B_DivD_float", 0);
pub const B_MinusD_RealFloatD_float = Witness("B_MinusD_RealFloatD_float", 3);
pub const B_RealFloatD_float = Witness("B_RealFloatD_float", 1);
pub const B_HashableD_u1 = Witness("B_HashableD_u1", 0);
pub const B_OrdD_u1 = Witness("B_OrdD_u1", 0);
pub const B_DivD_u1 = Witness("B_DivD_u1", 0);
pub const B_LogicalD_IntegralD_u1 = Witness("B_LogicalD_IntegralD_u1", 1);
pub const B_MinusD_IntegralD_u1 = Witness("B_MinusD_IntegralD_u1", 4);
pub const B_IntegralD_u1 = Witness("B_IntegralD_u1", 2);
pub const B_HashableD_u8 = Witness("B_HashableD_u8", 0);
pub const B_OrdD_u8 = Witness("B_OrdD_u8", 0);
pub const B_DivD_u8 = Witness("B_DivD_u8", 0);
pub const B_LogicalD_IntegralD_u8 = Witness("B_LogicalD_IntegralD_u8", 1);
pub const B_MinusD_IntegralD_u8 = Witness("B_MinusD_IntegralD_u8", 4);
pub const B_IntegralD_u8 = Witness("B_IntegralD_u8", 2);
pub const B_HashableD_u16 = Witness("B_HashableD_u16", 0);
pub const B_OrdD_u16 = Witness("B_OrdD_u16", 0);
pub const B_DivD_u16 = Witness("B_DivD_u16", 0);
pub const B_LogicalD_IntegralD_u16 = Witness("B_LogicalD_IntegralD_u16", 1);
pub const B_MinusD_IntegralD_u16 = Witness("B_MinusD_IntegralD_u16", 4);
pub const B_IntegralD_u16 = Witness("B_IntegralD_u16", 2);
pub const B_HashableD_u32 = Witness("B_HashableD_u32", 0);
pub const B_OrdD_u32 = Witness("B_OrdD_u32", 0);
pub const B_DivD_u32 = Witness("B_DivD_u32", 0);
pub const B_LogicalD_IntegralD_u32 = Witness("B_LogicalD_IntegralD_u32", 1);
pub const B_MinusD_IntegralD_u32 = Witness("B_MinusD_IntegralD_u32", 4);
pub const B_IntegralD_u32 = Witness("B_IntegralD_u32", 2);
pub const B_HashableD_u64 = Witness("B_HashableD_u64", 0);
pub const B_OrdD_u64 = Witness("B_OrdD_u64", 0);
pub const B_DivD_u64 = Witness("B_DivD_u64", 0);
pub const B_LogicalD_IntegralD_u64 = Witness("B_LogicalD_IntegralD_u64", 1);
pub const B_MinusD_IntegralD_u64 = Witness("B_MinusD_IntegralD_u64", 4);
pub const B_IntegralD_u64 = Witness("B_IntegralD_u64", 2);
pub const B_HashableD_i8 = Witness("B_HashableD_i8", 0);
pub const B_OrdD_i8 = Witness("B_OrdD_i8", 0);
pub const B_DivD_i8 = Witness("B_DivD_i8", 0);
pub const B_LogicalD_IntegralD_i8 = Witness("B_LogicalD_IntegralD_i8", 1);
pub const B_MinusD_IntegralD_i8 = Witness("B_MinusD_IntegralD_i8", 4);
pub const B_IntegralD_i8 = Witness("B_IntegralD_i8", 2);
pub const B_HashableD_i16 = Witness("B_HashableD_i16", 0);
pub const B_OrdD_i16 = Witness("B_OrdD_i16", 0);
pub const B_DivD_i16 = Witness("B_DivD_i16", 0);
pub const B_LogicalD_IntegralD_i16 = Witness("B_LogicalD_IntegralD_i16", 1);
pub const B_MinusD_IntegralD_i16 = Witness("B_MinusD_IntegralD_i16", 4);
pub const B_IntegralD_i16 = Witness("B_IntegralD_i16", 2);
pub const B_HashableD_i32 = Witness("B_HashableD_i32", 0);
pub const B_OrdD_i32 = Witness("B_OrdD_i32", 0);
pub const B_DivD_i32 = Witness("B_DivD_i32", 0);
pub const B_LogicalD_IntegralD_i32 = Witness("B_LogicalD_IntegralD_i32", 1);
pub const B_MinusD_IntegralD_i32 = Witness("B_MinusD_IntegralD_i32", 4);
pub const B_IntegralD_i32 = Witness("B_IntegralD_i32", 2);
pub const B_HashableD_int = Witness("B_HashableD_int", 0);
pub const B_ArrayElementD_int = Witness("B_ArrayElementD_int", 0);
pub const B_OrdD_int = Witness("B_OrdD_int", 0);
pub const B_MutIndexedD_array = Witness("B_MutIndexedD_array", 5);
pub const B_CollectionD_array = Witness("B_CollectionD_array", 1);
pub const B_ContainerD_array = Witness("B_ContainerD_array", 5);
pub const B_MutIndexedD_bitarray = Witness("B_MutIndexedD_bitarray", 4);
pub const B_ContainerD_bitarray = Witness("B_ContainerD_bitarray", 1);
pub const B_LogicalD_bitarray = Witness("B_LogicalD_bitarray", 0);
pub const B_SetD_bitset = Witness("B_SetD_bitset", 6);
pub const B_OrdD_SetD_bitset = Witness("B_OrdD_SetD_bitset", 4);
pub const B_LogicalD_SetD_bitset = Witness("B_LogicalD_SetD_bitset", 4);
pub const B_MinusD_SetD_bitset = Witness("B_MinusD_SetD_bitset", 4);
pub const B_DivD_int = Witness("B_DivD_int", 0);
pub const B_LogicalD_IntegralD_int = Witness("B_LogicalD_IntegralD_int", 1);
pub const B_MinusD_IntegralD_int = Witness("B_MinusD_IntegralD_int", 4);
pub const B_IntegralD_int = Witness("B_IntegralD_int", 2);
pub const B_HashableD_bigint = Witness("B_HashableD_bigint", 0);
pub const B_OrdD_bigint = Witness("B_OrdD_bigint", 0);
pub const B_DivD_bigint = Witness("B_DivD_bigint", 0);
pub const B_LogicalD_IntegralD_bigint = Witness("B_LogicalD_IntegralD_bigint", 1);
pub const B_MinusD_IntegralD_bigint = Witness("B_MinusD_IntegralD_bigint", 4);
pub const B_IntegralD_bigint = Witness("B_IntegralD_bigint", 2);
pub const B_HashableD_bool = Witness("B_HashableD_bool", 0);
pub const B_RandomD_EnvRandom = Witness("B_RandomD_EnvRandom", 0);
pub const B_OrdD_list = Witness("B_OrdD_list", 1);
pub const B_MappingD_dict = Witness("B_MappingD_dict", 9);
pub const B_IndexedD_MappingD_dict = Witness("B_IndexedD_MappingD_dict", 11);
pub const B_IIndexedD_MappingD_dict = Witness("B_IIndexedD_MappingD_dict", 10);
pub const B_SetD_set = Witness("B_SetD_set", 7);
pub const B_OrdD_SetD_set = Witness("B_OrdD_SetD_set", 5);
pub const B_LogicalD_SetD_set = Witness("B_LogicalD_SetD_set", 5);
pub const B_MinusD_SetD_set = Witness("B_MinusD_SetD_set", 5);

// The witness objects
pub const B_ShowD_intG_instance: B_ShowD_int = .of(.{});
pub const B_BoolD_intG_instance: B_BoolD_int = .of(.{});
pub const B_ShowD_i32G_instance: B_ShowD_i32 = .of(.{});
pub const B_BoolD_i32G_instance: B_BoolD_i32 = .of(.{});
pub const B_ShowD_i16G_instance: B_ShowD_i16 = .of(.{});
pub const B_BoolD_i16G_instance: B_BoolD_i16 = .of(.{});
pub const B_ShowD_i8G_instance: B_ShowD_i8 = .of(.{});
pub const B_BoolD_i8G_instance: B_BoolD_i8 = .of(.{});
pub const B_ShowD_u64G_instance: B_ShowD_u64 = .of(.{});
pub const B_BoolD_u64G_instance: B_BoolD_u64 = .of(.{});
pub const B_ShowD_u32G_instance: B_ShowD_u32 = .of(.{});
pub const B_BoolD_u32G_instance: B_BoolD_u32 = .of(.{});
pub const B_ShowD_u16G_instance: B_ShowD_u16 = .of(.{});
pub const B_BoolD_u16G_instance: B_BoolD_u16 = .of(.{});
pub const B_ShowD_u8G_instance: B_ShowD_u8 = .of(.{});
pub const B_BoolD_u8G_instance: B_BoolD_u8 = .of(.{});
pub const B_ShowD_u1G_instance: B_ShowD_u1 = .of(.{});
pub const B_BoolD_u1G_instance: B_BoolD_u1 = .of(.{});
pub const B_ShowD_bigintG_instance: B_ShowD_bigint = .of(.{});
pub const B_BoolD_bigintG_instance: B_BoolD_bigint = .of(.{});
pub const B_ShowD_floatG_instance: B_ShowD_float = .of(.{});
pub const B_BoolD_floatG_instance: B_BoolD_float = .of(.{});
pub const B_ShowD_boolG_instance: B_ShowD_bool = .of(.{});
pub const B_BoolD_boolG_instance: B_BoolD_bool = .of(.{});
pub const B_ShowD_complexG_instance: B_ShowD_complex = .of(.{});
pub const B_BoolD_complexG_instance: B_BoolD_complex = .of(.{});
pub const B_ShowD_cptrG_instance: B_ShowD_cptr = .of(.{});
pub const B_ShowD_sliceG_instance: B_ShowD_slice = .of(.{});
pub const B_BoolD_sliceG_instance: B_BoolD_slice = .of(.{});
pub const B_ShowD_rangeG_instance: B_ShowD_range = .of(.{});
pub const B_BoolD_rangeG_instance: B_BoolD_range = .of(.{});
pub const B_ShowD_hasherG_instance: B_ShowD_hasher = .of(.{});
pub const B_BoolD_hasherG_instance: B_BoolD_hasher = .of(.{});
pub const B_ShowD_bitarrayG_instance: B_ShowD_bitarray = .of(.{});
pub const B_BoolD_bitarrayG_instance: B_BoolD_bitarray = .of(.{});
pub const B_ShowD_bitsetG_instance: B_ShowD_bitset = .of(.{});
pub const B_BoolD_bitsetG_instance: B_BoolD_bitset = .of(.{});
pub const B_ShowD_strG_instance: B_ShowD_str = .of(.{});
pub const B_BoolD_strG_instance: B_BoolD_str = .of(.{});
pub const B_ShowD_bytesG_instance: B_ShowD_bytes = .of(.{});
pub const B_BoolD_bytesG_instance: B_BoolD_bytes = .of(.{});
pub const B_ShowD_bytearrayG_instance: B_ShowD_bytearray = .of(.{});
pub const B_BoolD_bytearrayG_instance: B_BoolD_bytearray = .of(.{});
pub const B_BoolD_listG_instance: B_BoolD_list = .of(.{});
pub const B_BoolD_ilistG_instance: B_BoolD_ilist = .of(.{});
pub const B_ShowD_BaseExceptionG_instance: B_ShowD_BaseException = .of(.{});
pub const B_ShowD_ExceptionG_instance: B_ShowD_Exception = .of(.{});
pub const B_ShowD_IndexErrorG_instance: B_ShowD_IndexError = .of(.{});
pub const B_ShowD_KeyErrorG_instance: B_ShowD_KeyError = .of(.{});
pub const B_ShowD_FileNotFoundErrorG_instance: B_ShowD_FileNotFoundError = .of(.{});
pub const B_ShowD_valueG_instance: B_ShowD_value = .of(.{});
pub const B_BoolD_valueG_instance: B_BoolD_value = .of(.{});
pub const B_ShowD_objectG_instance: B_ShowD_object = .of(.{});
pub const B_BoolD_objectG_instance: B_BoolD_object = .of(.{});
pub const B_HashableD_bytesG_instance: B_HashableD_bytes = .of(.{});
pub const B_TimesD_bytesG_instance: B_TimesD_bytes = .of(.{});
pub const B_ContainerD_bytesG_instance: B_ContainerD_bytes = .of(.{&B_OrdD_intG_instance});
pub const B_ISliceableD_bytesG_instance: B_ISliceableD_bytes = .of(.{
    &B_OrdD_intG_instance,
    &B_ShowD_intG_instance,
});
pub const B_OrdD_bytesG_instance: B_OrdD_bytes = .of(.{});
pub const B_ContainerD_bytearrayG_instance: B_ContainerD_bytearray = .of(.{
    &B_OrdD_intG_instance,
    &B_CollectionD_SequenceD_bytearrayG_instance,
    &B_CollectionD_SequenceD_bytearrayG_instance,
});
pub const B_TimesD_SequenceD_bytearrayG_instance: B_TimesD_SequenceD_bytearray = .of(.{
    &B_SequenceD_bytearrayG_instance,
    &B_SequenceD_bytearrayG_instance,
});
pub const B_CollectionD_SequenceD_bytearrayG_instance: B_CollectionD_SequenceD_bytearray = .of(.{
    &B_SequenceD_bytearrayG_instance,
    &B_SequenceD_bytearrayG_instance,
});
pub const B_IndexedD_SliceableD_SequenceD_bytearrayG_instance: B_IndexedD_SliceableD_SequenceD_bytearray = .of(.{
    &B_OrdD_intG_instance,
    &B_ShowD_intG_instance,
    &B_OrdD_intG_instance,
    &B_ShowD_intG_instance,
    &B_OrdD_intG_instance,
    &B_ShowD_intG_instance,
    &B_SliceableD_SequenceD_bytearrayG_instance,
    &B_SequenceD_bytearrayG_instance,
});
pub const B_SliceableD_SequenceD_bytearrayG_instance: B_SliceableD_SequenceD_bytearray = .of(.{
    &B_OrdD_intG_instance,
    &B_ShowD_intG_instance,
    &B_IndexedD_SliceableD_SequenceD_bytearrayG_instance,
    &B_SequenceD_bytearrayG_instance,
});
pub const B_SequenceD_bytearrayG_instance: B_SequenceD_bytearray = .of(.{
    &B_OrdD_intG_instance,
    &B_ShowD_intG_instance,
    &B_CollectionD_SequenceD_bytearrayG_instance,
    &B_TimesD_SequenceD_bytearrayG_instance,
    &B_SliceableD_SequenceD_bytearrayG_instance,
});
pub const B_OrdD_bytearrayG_instance: B_OrdD_bytearray = .of(.{});
pub const B_HashableD_strG_instance: B_HashableD_str = .of(.{});
pub const B_TimesD_strG_instance: B_TimesD_str = .of(.{});
pub const B_ISliceableD_strG_instance: B_ISliceableD_str = .of(.{
    &B_OrdD_intG_instance,
    &B_ShowD_intG_instance,
});
pub const B_ContainerD_strG_instance: B_ContainerD_str = .of(.{&B_OrdD_strG_instance});
pub const B_OrdD_strG_instance: B_OrdD_str = .of(.{});
pub const B_IterableD_IteratorG_instance: B_IterableD_Iterator = .of(.{});
pub const B_TimesD_SequenceD_listG_instance: B_TimesD_SequenceD_list = .of(.{
    &B_SequenceD_listG_instance,
    &B_SequenceD_listG_instance,
});
pub const B_CollectionD_SequenceD_listG_instance: B_CollectionD_SequenceD_list = .of(.{
    &B_SequenceD_listG_instance,
    &B_SequenceD_listG_instance,
});
pub const B_IndexedD_SliceableD_SequenceD_listG_instance: B_IndexedD_SliceableD_SequenceD_list = .of(.{
    &B_OrdD_intG_instance,
    &B_ShowD_intG_instance,
    &B_OrdD_intG_instance,
    &B_ShowD_intG_instance,
    &B_OrdD_intG_instance,
    &B_ShowD_intG_instance,
    &B_SliceableD_SequenceD_listG_instance,
    &B_SequenceD_listG_instance,
});
pub const B_SliceableD_SequenceD_listG_instance: B_SliceableD_SequenceD_list = .of(.{
    &B_OrdD_intG_instance,
    &B_ShowD_intG_instance,
    &B_IndexedD_SliceableD_SequenceD_listG_instance,
    &B_SequenceD_listG_instance,
});
pub const B_SequenceD_listG_instance: B_SequenceD_list = .of(.{
    &B_OrdD_intG_instance,
    &B_ShowD_intG_instance,
    &B_CollectionD_SequenceD_listG_instance,
    &B_TimesD_SequenceD_listG_instance,
    &B_SliceableD_SequenceD_listG_instance,
});
pub const B_FreezeD_listG_instance: B_FreezeD_list = .of(.{});
pub const B_TimesD_ISequenceD_ilistG_instance: B_TimesD_ISequenceD_ilist = .of(.{
    &B_ISequenceD_ilistG_instance,
});
pub const B_CollectionD_ISequenceD_ilistG_instance: B_CollectionD_ISequenceD_ilist = .of(.{
    &B_ISequenceD_ilistG_instance,
});
pub const B_ISequenceD_ilistG_instance: B_ISequenceD_ilist = .of(.{
    &B_OrdD_intG_instance,
    &B_ShowD_intG_instance,
    &B_CollectionD_ISequenceD_ilistG_instance,
    &B_TimesD_ISequenceD_ilistG_instance,
});
pub const B_HashableD_complexG_instance: B_HashableD_complex = .of(.{});
pub const B_EqD_complexG_instance: B_EqD_complex = .of(.{});
pub const B_EqD_cptrG_instance: B_EqD_cptr = .of(.{});
pub const B_DivD_complexG_instance: B_DivD_complex = .of(.{});
pub const B_MinusD_NumberD_complexG_instance: B_MinusD_NumberD_complex = .of(.{
    &B_NumberD_complexG_instance,
});
pub const B_NumberD_complexG_instance: B_NumberD_complex = .of(.{
    &B_MinusD_NumberD_complexG_instance,
});
pub const B_HashableD_floatG_instance: B_HashableD_float = .of(.{});
pub const B_ArrayElementD_floatG_instance: B_ArrayElementD_float = .of(.{});
pub const B_OrdD_floatG_instance: B_OrdD_float = .of(.{});
pub const B_DivD_floatG_instance: B_DivD_float = .of(.{});
pub const B_MinusD_RealFloatD_floatG_instance: B_MinusD_RealFloatD_float = .of(.{
    &B_RealFloatD_floatG_instance,
    &B_RealFloatD_floatG_instance,
    &B_RealFloatD_floatG_instance,
});
pub const B_RealFloatD_floatG_instance: B_RealFloatD_float = .of(.{
    &B_MinusD_RealFloatD_floatG_instance,
});
pub const B_HashableD_u1G_instance: B_HashableD_u1 = .of(.{});
pub const B_OrdD_u1G_instance: B_OrdD_u1 = .of(.{});
pub const B_DivD_u1G_instance: B_DivD_u1 = .of(.{});
pub const B_LogicalD_IntegralD_u1G_instance: B_LogicalD_IntegralD_u1 = .of(.{
    &B_IntegralD_u1G_instance,
});
pub const B_MinusD_IntegralD_u1G_instance: B_MinusD_IntegralD_u1 = .of(.{
    &B_IntegralD_u1G_instance,
    &B_IntegralD_u1G_instance,
    &B_IntegralD_u1G_instance,
    &B_IntegralD_u1G_instance,
});
pub const B_IntegralD_u1G_instance: B_IntegralD_u1 = .of(.{
    &B_MinusD_IntegralD_u1G_instance,
    &B_LogicalD_IntegralD_u1G_instance,
});
pub const B_HashableD_u8G_instance: B_HashableD_u8 = .of(.{});
pub const B_OrdD_u8G_instance: B_OrdD_u8 = .of(.{});
pub const B_DivD_u8G_instance: B_DivD_u8 = .of(.{});
pub const B_LogicalD_IntegralD_u8G_instance: B_LogicalD_IntegralD_u8 = .of(.{
    &B_IntegralD_u8G_instance,
});
pub const B_MinusD_IntegralD_u8G_instance: B_MinusD_IntegralD_u8 = .of(.{
    &B_IntegralD_u8G_instance,
    &B_IntegralD_u8G_instance,
    &B_IntegralD_u8G_instance,
    &B_IntegralD_u8G_instance,
});
pub const B_IntegralD_u8G_instance: B_IntegralD_u8 = .of(.{
    &B_MinusD_IntegralD_u8G_instance,
    &B_LogicalD_IntegralD_u8G_instance,
});
pub const B_HashableD_u16G_instance: B_HashableD_u16 = .of(.{});
pub const B_OrdD_u16G_instance: B_OrdD_u16 = .of(.{});
pub const B_DivD_u16G_instance: B_DivD_u16 = .of(.{});
pub const B_LogicalD_IntegralD_u16G_instance: B_LogicalD_IntegralD_u16 = .of(.{
    &B_IntegralD_u16G_instance,
});
pub const B_MinusD_IntegralD_u16G_instance: B_MinusD_IntegralD_u16 = .of(.{
    &B_IntegralD_u16G_instance,
    &B_IntegralD_u16G_instance,
    &B_IntegralD_u16G_instance,
    &B_IntegralD_u16G_instance,
});
pub const B_IntegralD_u16G_instance: B_IntegralD_u16 = .of(.{
    &B_MinusD_IntegralD_u16G_instance,
    &B_LogicalD_IntegralD_u16G_instance,
});
pub const B_HashableD_u32G_instance: B_HashableD_u32 = .of(.{});
pub const B_OrdD_u32G_instance: B_OrdD_u32 = .of(.{});
pub const B_DivD_u32G_instance: B_DivD_u32 = .of(.{});
pub const B_LogicalD_IntegralD_u32G_instance: B_LogicalD_IntegralD_u32 = .of(.{
    &B_IntegralD_u32G_instance,
});
pub const B_MinusD_IntegralD_u32G_instance: B_MinusD_IntegralD_u32 = .of(.{
    &B_IntegralD_u32G_instance,
    &B_IntegralD_u32G_instance,
    &B_IntegralD_u32G_instance,
    &B_IntegralD_u32G_instance,
});
pub const B_IntegralD_u32G_instance: B_IntegralD_u32 = .of(.{
    &B_MinusD_IntegralD_u32G_instance,
    &B_LogicalD_IntegralD_u32G_instance,
});
pub const B_HashableD_u64G_instance: B_HashableD_u64 = .of(.{});
pub const B_OrdD_u64G_instance: B_OrdD_u64 = .of(.{});
pub const B_DivD_u64G_instance: B_DivD_u64 = .of(.{});
pub const B_LogicalD_IntegralD_u64G_instance: B_LogicalD_IntegralD_u64 = .of(.{
    &B_IntegralD_u64G_instance,
});
pub const B_MinusD_IntegralD_u64G_instance: B_MinusD_IntegralD_u64 = .of(.{
    &B_IntegralD_u64G_instance,
    &B_IntegralD_u64G_instance,
    &B_IntegralD_u64G_instance,
    &B_IntegralD_u64G_instance,
});
pub const B_IntegralD_u64G_instance: B_IntegralD_u64 = .of(.{
    &B_MinusD_IntegralD_u64G_instance,
    &B_LogicalD_IntegralD_u64G_instance,
});
pub const B_HashableD_i8G_instance: B_HashableD_i8 = .of(.{});
pub const B_OrdD_i8G_instance: B_OrdD_i8 = .of(.{});
pub const B_DivD_i8G_instance: B_DivD_i8 = .of(.{});
pub const B_LogicalD_IntegralD_i8G_instance: B_LogicalD_IntegralD_i8 = .of(.{
    &B_IntegralD_i8G_instance,
});
pub const B_MinusD_IntegralD_i8G_instance: B_MinusD_IntegralD_i8 = .of(.{
    &B_IntegralD_i8G_instance,
    &B_IntegralD_i8G_instance,
    &B_IntegralD_i8G_instance,
    &B_IntegralD_i8G_instance,
});
pub const B_IntegralD_i8G_instance: B_IntegralD_i8 = .of(.{
    &B_MinusD_IntegralD_i8G_instance,
    &B_LogicalD_IntegralD_i8G_instance,
});
pub const B_HashableD_i16G_instance: B_HashableD_i16 = .of(.{});
pub const B_OrdD_i16G_instance: B_OrdD_i16 = .of(.{});
pub const B_DivD_i16G_instance: B_DivD_i16 = .of(.{});
pub const B_LogicalD_IntegralD_i16G_instance: B_LogicalD_IntegralD_i16 = .of(.{
    &B_IntegralD_i16G_instance,
});
pub const B_MinusD_IntegralD_i16G_instance: B_MinusD_IntegralD_i16 = .of(.{
    &B_IntegralD_i16G_instance,
    &B_IntegralD_i16G_instance,
    &B_IntegralD_i16G_instance,
    &B_IntegralD_i16G_instance,
});
pub const B_IntegralD_i16G_instance: B_IntegralD_i16 = .of(.{
    &B_MinusD_IntegralD_i16G_instance,
    &B_LogicalD_IntegralD_i16G_instance,
});
pub const B_HashableD_i32G_instance: B_HashableD_i32 = .of(.{});
pub const B_OrdD_i32G_instance: B_OrdD_i32 = .of(.{});
pub const B_DivD_i32G_instance: B_DivD_i32 = .of(.{});
pub const B_LogicalD_IntegralD_i32G_instance: B_LogicalD_IntegralD_i32 = .of(.{
    &B_IntegralD_i32G_instance,
});
pub const B_MinusD_IntegralD_i32G_instance: B_MinusD_IntegralD_i32 = .of(.{
    &B_IntegralD_i32G_instance,
    &B_IntegralD_i32G_instance,
    &B_IntegralD_i32G_instance,
    &B_IntegralD_i32G_instance,
});
pub const B_IntegralD_i32G_instance: B_IntegralD_i32 = .of(.{
    &B_MinusD_IntegralD_i32G_instance,
    &B_LogicalD_IntegralD_i32G_instance,
});
pub const B_HashableD_intG_instance: B_HashableD_int = .of(.{});
pub const B_ArrayElementD_intG_instance: B_ArrayElementD_int = .of(.{});
pub const B_OrdD_intG_instance: B_OrdD_int = .of(.{});
pub const B_MutIndexedD_arrayD_intG_instance: B_MutIndexedD_array = .of(.{
    &B_OrdD_intG_instance,
    &B_ShowD_intG_instance,
    &B_OrdD_intG_instance,
    &B_ShowD_intG_instance,
    &B_ArrayElementD_intG_instance,
});
pub const B_MutIndexedD_arrayD_floatG_instance: B_MutIndexedD_array = .of(.{
    &B_OrdD_intG_instance,
    &B_ShowD_intG_instance,
    &B_OrdD_intG_instance,
    &B_ShowD_intG_instance,
    &B_ArrayElementD_floatG_instance,
});
pub const B_CollectionD_arrayD_intG_instance: B_CollectionD_array = .of(.{
    &B_ArrayElementD_intG_instance,
});
pub const B_CollectionD_arrayD_floatG_instance: B_CollectionD_array = .of(.{
    &B_ArrayElementD_floatG_instance,
});
// Iterable and Collection both use the same parent witness.
pub const B_ContainerD_arrayD_intG_instance: B_ContainerD_array = .of(.{
    &B_OrdD_intG_instance,
    &B_CollectionD_arrayD_intG_instance,
    &B_CollectionD_arrayD_intG_instance,
    &B_ArrayElementD_intG_instance,
    &B_OrdD_intG_instance,
});
pub const B_ContainerD_arrayD_floatG_instance: B_ContainerD_array = .of(.{
    &B_OrdD_floatG_instance,
    &B_CollectionD_arrayD_floatG_instance,
    &B_CollectionD_arrayD_floatG_instance,
    &B_ArrayElementD_floatG_instance,
    &B_OrdD_floatG_instance,
});
pub const B_MutIndexedD_bitarrayG_instance: B_MutIndexedD_bitarray = .of(.{
    &B_OrdD_intG_instance,
    &B_ShowD_intG_instance,
    &B_OrdD_intG_instance,
    &B_ShowD_intG_instance,
});
pub const B_ContainerD_bitarrayG_instance: B_ContainerD_bitarray = .of(.{
    &B_HashableD_boolG_instance,
});
pub const B_LogicalD_bitarrayG_instance: B_LogicalD_bitarray = .of(.{});
pub const B_SetD_bitsetG_instance: B_SetD_bitset = .of(.{
    &B_OrdD_intG_instance,
    &B_OrdD_intG_instance,
    &B_OrdD_SetD_bitsetG_instance,
    &B_LogicalD_SetD_bitsetG_instance,
    &B_MinusD_SetD_bitsetG_instance,
    &B_OrdD_intG_instance,
});
pub const B_OrdD_SetD_bitsetG_instance: B_OrdD_SetD_bitset = .of(.{
    &B_OrdD_intG_instance,
    &B_SetD_bitsetG_instance,
    &B_OrdD_intG_instance,
    &B_SetD_bitsetG_instance,
});
pub const B_LogicalD_SetD_bitsetG_instance: B_LogicalD_SetD_bitset = .of(.{
    &B_OrdD_intG_instance,
    &B_SetD_bitsetG_instance,
    &B_OrdD_intG_instance,
    &B_SetD_bitsetG_instance,
});
pub const B_MinusD_SetD_bitsetG_instance: B_MinusD_SetD_bitset = .of(.{
    &B_OrdD_intG_instance,
    &B_SetD_bitsetG_instance,
    &B_OrdD_intG_instance,
    &B_SetD_bitsetG_instance,
});
pub const B_DivD_intG_instance: B_DivD_int = .of(.{});
pub const B_LogicalD_IntegralD_intG_instance: B_LogicalD_IntegralD_int = .of(.{
    &B_IntegralD_intG_instance,
});
pub const B_MinusD_IntegralD_intG_instance: B_MinusD_IntegralD_int = .of(.{
    &B_IntegralD_intG_instance,
    &B_IntegralD_intG_instance,
    &B_IntegralD_intG_instance,
    &B_IntegralD_intG_instance,
});
pub const B_IntegralD_intG_instance: B_IntegralD_int = .of(.{
    &B_MinusD_IntegralD_intG_instance,
    &B_LogicalD_IntegralD_intG_instance,
});
pub const B_HashableD_bigintG_instance: B_HashableD_bigint = .of(.{});
pub const B_OrdD_bigintG_instance: B_OrdD_bigint = .of(.{});
pub const B_DivD_bigintG_instance: B_DivD_bigint = .of(.{});
pub const B_LogicalD_IntegralD_bigintG_instance: B_LogicalD_IntegralD_bigint = .of(.{
    &B_IntegralD_bigintG_instance,
});
pub const B_MinusD_IntegralD_bigintG_instance: B_MinusD_IntegralD_bigint = .of(.{
    &B_IntegralD_bigintG_instance,
    &B_IntegralD_bigintG_instance,
    &B_IntegralD_bigintG_instance,
    &B_IntegralD_bigintG_instance,
});
pub const B_IntegralD_bigintG_instance: B_IntegralD_bigint = .of(.{
    &B_MinusD_IntegralD_bigintG_instance,
    &B_LogicalD_IntegralD_bigintG_instance,
});
pub const B_HashableD_boolG_instance: B_HashableD_bool = .of(.{});
pub const B_RandomD_EnvRandomG_instance: B_RandomD_EnvRandom = .of(.{});
pub const B_OrdD_listD_bytesG_instance: B_OrdD_list = .of(.{&B_OrdD_bytesG_instance});
pub const B_MappingD_dictD_strG_instance: B_MappingD_dict = .of(.{
    &B_HashableD_strG_instance,
    &B_HashableD_strG_instance,
    &B_ShowD_strG_instance,
    &B_IIndexedD_MappingD_dictD_strG_instance,
    &B_HashableD_strG_instance,
    &B_ShowD_strG_instance,
    &B_IndexedD_MappingD_dictD_strG_instance,
    &B_HashableD_strG_instance,
    &B_ShowD_strG_instance,
});
pub const B_IndexedD_MappingD_dictD_strG_instance: B_IndexedD_MappingD_dict = .of(.{
    &B_HashableD_strG_instance,
    &B_ShowD_strG_instance,
    &B_HashableD_strG_instance,
    &B_ShowD_strG_instance,
    &B_HashableD_strG_instance,
    &B_ShowD_strG_instance,
    &B_HashableD_strG_instance,
    &B_ShowD_strG_instance,
    &B_MappingD_dictD_strG_instance,
    &B_HashableD_strG_instance,
    &B_ShowD_strG_instance,
});
pub const B_IIndexedD_MappingD_dictD_strG_instance: B_IIndexedD_MappingD_dict = .of(.{
    &B_HashableD_strG_instance,
    &B_ShowD_strG_instance,
    &B_HashableD_strG_instance,
    &B_ShowD_strG_instance,
    &B_MappingD_dictD_strG_instance,
    &B_HashableD_strG_instance,
    &B_ShowD_strG_instance,
    &B_MappingD_dictD_strG_instance,
    &B_HashableD_strG_instance,
    &B_ShowD_strG_instance,
});
pub const B_MappingD_dictD_intG_instance: B_MappingD_dict = .of(.{
    &B_HashableD_intG_instance,
    &B_HashableD_intG_instance,
    &B_ShowD_intG_instance,
    &B_IIndexedD_MappingD_dictD_intG_instance,
    &B_HashableD_intG_instance,
    &B_ShowD_intG_instance,
    &B_IndexedD_MappingD_dictD_intG_instance,
    &B_HashableD_intG_instance,
    &B_ShowD_intG_instance,
});
pub const B_IndexedD_MappingD_dictD_intG_instance: B_IndexedD_MappingD_dict = .of(.{
    &B_HashableD_intG_instance,
    &B_ShowD_intG_instance,
    &B_HashableD_intG_instance,
    &B_ShowD_intG_instance,
    &B_HashableD_intG_instance,
    &B_ShowD_intG_instance,
    &B_HashableD_intG_instance,
    &B_ShowD_intG_instance,
    &B_MappingD_dictD_intG_instance,
    &B_HashableD_intG_instance,
    &B_ShowD_intG_instance,
});
pub const B_IIndexedD_MappingD_dictD_intG_instance: B_IIndexedD_MappingD_dict = .of(.{
    &B_HashableD_intG_instance,
    &B_ShowD_intG_instance,
    &B_HashableD_intG_instance,
    &B_ShowD_intG_instance,
    &B_MappingD_dictD_intG_instance,
    &B_HashableD_intG_instance,
    &B_ShowD_intG_instance,
    &B_MappingD_dictD_intG_instance,
    &B_HashableD_intG_instance,
    &B_ShowD_intG_instance,
});
pub const B_MappingD_dictD_u64G_instance: B_MappingD_dict = .of(.{
    &B_HashableD_u64G_instance,
    &B_HashableD_u64G_instance,
    &B_ShowD_u64G_instance,
    &B_IIndexedD_MappingD_dictD_u64G_instance,
    &B_HashableD_u64G_instance,
    &B_ShowD_u64G_instance,
    &B_IndexedD_MappingD_dictD_u64G_instance,
    &B_HashableD_u64G_instance,
    &B_ShowD_u64G_instance,
});
pub const B_IndexedD_MappingD_dictD_u64G_instance: B_IndexedD_MappingD_dict = .of(.{
    &B_HashableD_u64G_instance,
    &B_ShowD_u64G_instance,
    &B_HashableD_u64G_instance,
    &B_ShowD_u64G_instance,
    &B_HashableD_u64G_instance,
    &B_ShowD_u64G_instance,
    &B_HashableD_u64G_instance,
    &B_ShowD_u64G_instance,
    &B_MappingD_dictD_u64G_instance,
    &B_HashableD_u64G_instance,
    &B_ShowD_u64G_instance,
});
pub const B_IIndexedD_MappingD_dictD_u64G_instance: B_IIndexedD_MappingD_dict = .of(.{
    &B_HashableD_u64G_instance,
    &B_ShowD_u64G_instance,
    &B_HashableD_u64G_instance,
    &B_ShowD_u64G_instance,
    &B_MappingD_dictD_u64G_instance,
    &B_HashableD_u64G_instance,
    &B_ShowD_u64G_instance,
    &B_MappingD_dictD_u64G_instance,
    &B_HashableD_u64G_instance,
    &B_ShowD_u64G_instance,
});
pub const B_MappingD_dictD_bytesG_instance: B_MappingD_dict = .of(.{
    &B_HashableD_bytesG_instance,
    &B_HashableD_bytesG_instance,
    &B_ShowD_bytesG_instance,
    &B_IIndexedD_MappingD_dictD_bytesG_instance,
    &B_HashableD_bytesG_instance,
    &B_ShowD_bytesG_instance,
    &B_IndexedD_MappingD_dictD_bytesG_instance,
    &B_HashableD_bytesG_instance,
    &B_ShowD_bytesG_instance,
});
pub const B_IndexedD_MappingD_dictD_bytesG_instance: B_IndexedD_MappingD_dict = .of(.{
    &B_HashableD_bytesG_instance,
    &B_ShowD_bytesG_instance,
    &B_HashableD_bytesG_instance,
    &B_ShowD_bytesG_instance,
    &B_HashableD_bytesG_instance,
    &B_ShowD_bytesG_instance,
    &B_HashableD_bytesG_instance,
    &B_ShowD_bytesG_instance,
    &B_MappingD_dictD_bytesG_instance,
    &B_HashableD_bytesG_instance,
    &B_ShowD_bytesG_instance,
});
pub const B_IIndexedD_MappingD_dictD_bytesG_instance: B_IIndexedD_MappingD_dict = .of(.{
    &B_HashableD_bytesG_instance,
    &B_ShowD_bytesG_instance,
    &B_HashableD_bytesG_instance,
    &B_ShowD_bytesG_instance,
    &B_MappingD_dictD_bytesG_instance,
    &B_HashableD_bytesG_instance,
    &B_ShowD_bytesG_instance,
    &B_MappingD_dictD_bytesG_instance,
    &B_HashableD_bytesG_instance,
    &B_ShowD_bytesG_instance,
});
pub const B_SetD_setD_strG_instance: B_SetD_set = .of(.{
    &B_HashableD_strG_instance,
    &B_HashableD_strG_instance,
    &B_OrdD_SetD_setD_strG_instance,
    &B_LogicalD_SetD_setD_strG_instance,
    &B_MinusD_SetD_setD_strG_instance,
    &B_HashableD_strG_instance,
    &B_HashableD_strG_instance,
});
pub const B_OrdD_SetD_setD_strG_instance: B_OrdD_SetD_set = .of(.{
    &B_HashableD_strG_instance,
    &B_SetD_setD_strG_instance,
    &B_HashableD_strG_instance,
    &B_SetD_setD_strG_instance,
    &B_HashableD_strG_instance,
});
pub const B_LogicalD_SetD_setD_strG_instance: B_LogicalD_SetD_set = .of(.{
    &B_HashableD_strG_instance,
    &B_SetD_setD_strG_instance,
    &B_HashableD_strG_instance,
    &B_SetD_setD_strG_instance,
    &B_HashableD_strG_instance,
});
pub const B_MinusD_SetD_setD_strG_instance: B_MinusD_SetD_set = .of(.{
    &B_HashableD_strG_instance,
    &B_SetD_setD_strG_instance,
    &B_HashableD_strG_instance,
    &B_SetD_setD_strG_instance,
    &B_HashableD_strG_instance,
});
pub const B_SetD_setD_intG_instance: B_SetD_set = .of(.{
    &B_HashableD_intG_instance,
    &B_HashableD_intG_instance,
    &B_OrdD_SetD_setD_intG_instance,
    &B_LogicalD_SetD_setD_intG_instance,
    &B_MinusD_SetD_setD_intG_instance,
    &B_HashableD_intG_instance,
    &B_HashableD_intG_instance,
});
pub const B_OrdD_SetD_setD_intG_instance: B_OrdD_SetD_set = .of(.{
    &B_HashableD_intG_instance,
    &B_SetD_setD_intG_instance,
    &B_HashableD_intG_instance,
    &B_SetD_setD_intG_instance,
    &B_HashableD_intG_instance,
});
pub const B_LogicalD_SetD_setD_intG_instance: B_LogicalD_SetD_set = .of(.{
    &B_HashableD_intG_instance,
    &B_SetD_setD_intG_instance,
    &B_HashableD_intG_instance,
    &B_SetD_setD_intG_instance,
    &B_HashableD_intG_instance,
});
pub const B_MinusD_SetD_setD_intG_instance: B_MinusD_SetD_set = .of(.{
    &B_HashableD_intG_instance,
    &B_SetD_setD_intG_instance,
    &B_HashableD_intG_instance,
    &B_SetD_setD_intG_instance,
    &B_HashableD_intG_instance,
});
pub const B_SetD_setD_u64G_instance: B_SetD_set = .of(.{
    &B_HashableD_u64G_instance,
    &B_HashableD_u64G_instance,
    &B_OrdD_SetD_setD_u64G_instance,
    &B_LogicalD_SetD_setD_u64G_instance,
    &B_MinusD_SetD_setD_u64G_instance,
    &B_HashableD_u64G_instance,
    &B_HashableD_u64G_instance,
});
pub const B_OrdD_SetD_setD_u64G_instance: B_OrdD_SetD_set = .of(.{
    &B_HashableD_u64G_instance,
    &B_SetD_setD_u64G_instance,
    &B_HashableD_u64G_instance,
    &B_SetD_setD_u64G_instance,
    &B_HashableD_u64G_instance,
});
pub const B_LogicalD_SetD_setD_u64G_instance: B_LogicalD_SetD_set = .of(.{
    &B_HashableD_u64G_instance,
    &B_SetD_setD_u64G_instance,
    &B_HashableD_u64G_instance,
    &B_SetD_setD_u64G_instance,
    &B_HashableD_u64G_instance,
});
pub const B_MinusD_SetD_setD_u64G_instance: B_MinusD_SetD_set = .of(.{
    &B_HashableD_u64G_instance,
    &B_SetD_setD_u64G_instance,
    &B_HashableD_u64G_instance,
    &B_SetD_setD_u64G_instance,
    &B_HashableD_u64G_instance,
});
pub const B_SetD_setD_bytesG_instance: B_SetD_set = .of(.{
    &B_HashableD_bytesG_instance,
    &B_HashableD_bytesG_instance,
    &B_OrdD_SetD_setD_bytesG_instance,
    &B_LogicalD_SetD_setD_bytesG_instance,
    &B_MinusD_SetD_setD_bytesG_instance,
    &B_HashableD_bytesG_instance,
    &B_HashableD_bytesG_instance,
});
pub const B_OrdD_SetD_setD_bytesG_instance: B_OrdD_SetD_set = .of(.{
    &B_HashableD_bytesG_instance,
    &B_SetD_setD_bytesG_instance,
    &B_HashableD_bytesG_instance,
    &B_SetD_setD_bytesG_instance,
    &B_HashableD_bytesG_instance,
});
pub const B_LogicalD_SetD_setD_bytesG_instance: B_LogicalD_SetD_set = .of(.{
    &B_HashableD_bytesG_instance,
    &B_SetD_setD_bytesG_instance,
    &B_HashableD_bytesG_instance,
    &B_SetD_setD_bytesG_instance,
    &B_HashableD_bytesG_instance,
});
pub const B_MinusD_SetD_setD_bytesG_instance: B_MinusD_SetD_set = .of(.{
    &B_HashableD_bytesG_instance,
    &B_SetD_setD_bytesG_instance,
    &B_HashableD_bytesG_instance,
    &B_SetD_setD_bytesG_instance,
    &B_HashableD_bytesG_instance,
});

// The pointers to the witness objects that the compiler names
pub const witnesses = struct {
    pub const B_ShowD_intG_witness: *const B_ShowD_int = &B_ShowD_intG_instance;
    pub const B_BoolD_intG_witness: *const B_BoolD_int = &B_BoolD_intG_instance;
    pub const B_ShowD_i32G_witness: *const B_ShowD_i32 = &B_ShowD_i32G_instance;
    pub const B_BoolD_i32G_witness: *const B_BoolD_i32 = &B_BoolD_i32G_instance;
    pub const B_ShowD_i16G_witness: *const B_ShowD_i16 = &B_ShowD_i16G_instance;
    pub const B_BoolD_i16G_witness: *const B_BoolD_i16 = &B_BoolD_i16G_instance;
    pub const B_ShowD_i8G_witness: *const B_ShowD_i8 = &B_ShowD_i8G_instance;
    pub const B_BoolD_i8G_witness: *const B_BoolD_i8 = &B_BoolD_i8G_instance;
    pub const B_ShowD_u64G_witness: *const B_ShowD_u64 = &B_ShowD_u64G_instance;
    pub const B_BoolD_u64G_witness: *const B_BoolD_u64 = &B_BoolD_u64G_instance;
    pub const B_ShowD_u32G_witness: *const B_ShowD_u32 = &B_ShowD_u32G_instance;
    pub const B_BoolD_u32G_witness: *const B_BoolD_u32 = &B_BoolD_u32G_instance;
    pub const B_ShowD_u16G_witness: *const B_ShowD_u16 = &B_ShowD_u16G_instance;
    pub const B_BoolD_u16G_witness: *const B_BoolD_u16 = &B_BoolD_u16G_instance;
    pub const B_ShowD_u8G_witness: *const B_ShowD_u8 = &B_ShowD_u8G_instance;
    pub const B_BoolD_u8G_witness: *const B_BoolD_u8 = &B_BoolD_u8G_instance;
    pub const B_ShowD_u1G_witness: *const B_ShowD_u1 = &B_ShowD_u1G_instance;
    pub const B_BoolD_u1G_witness: *const B_BoolD_u1 = &B_BoolD_u1G_instance;
    pub const B_ShowD_bigintG_witness: *const B_ShowD_bigint = &B_ShowD_bigintG_instance;
    pub const B_BoolD_bigintG_witness: *const B_BoolD_bigint = &B_BoolD_bigintG_instance;
    pub const B_ShowD_floatG_witness: *const B_ShowD_float = &B_ShowD_floatG_instance;
    pub const B_BoolD_floatG_witness: *const B_BoolD_float = &B_BoolD_floatG_instance;
    pub const B_ShowD_boolG_witness: *const B_ShowD_bool = &B_ShowD_boolG_instance;
    pub const B_BoolD_boolG_witness: *const B_BoolD_bool = &B_BoolD_boolG_instance;
    pub const B_ShowD_complexG_witness: *const B_ShowD_complex = &B_ShowD_complexG_instance;
    pub const B_BoolD_complexG_witness: *const B_BoolD_complex = &B_BoolD_complexG_instance;
    pub const B_ShowD_cptrG_witness: *const B_ShowD_cptr = &B_ShowD_cptrG_instance;
    pub const B_ShowD_sliceG_witness: *const B_ShowD_slice = &B_ShowD_sliceG_instance;
    pub const B_BoolD_sliceG_witness: *const B_BoolD_slice = &B_BoolD_sliceG_instance;
    pub const B_ShowD_rangeG_witness: *const B_ShowD_range = &B_ShowD_rangeG_instance;
    pub const B_BoolD_rangeG_witness: *const B_BoolD_range = &B_BoolD_rangeG_instance;
    pub const B_ShowD_hasherG_witness: *const B_ShowD_hasher = &B_ShowD_hasherG_instance;
    pub const B_BoolD_hasherG_witness: *const B_BoolD_hasher = &B_BoolD_hasherG_instance;
    pub const B_ShowD_bitarrayG_witness: *const B_ShowD_bitarray = &B_ShowD_bitarrayG_instance;
    pub const B_BoolD_bitarrayG_witness: *const B_BoolD_bitarray = &B_BoolD_bitarrayG_instance;
    pub const B_ShowD_bitsetG_witness: *const B_ShowD_bitset = &B_ShowD_bitsetG_instance;
    pub const B_BoolD_bitsetG_witness: *const B_BoolD_bitset = &B_BoolD_bitsetG_instance;
    pub const B_ShowD_strG_witness: *const B_ShowD_str = &B_ShowD_strG_instance;
    pub const B_BoolD_strG_witness: *const B_BoolD_str = &B_BoolD_strG_instance;
    pub const B_ShowD_bytesG_witness: *const B_ShowD_bytes = &B_ShowD_bytesG_instance;
    pub const B_BoolD_bytesG_witness: *const B_BoolD_bytes = &B_BoolD_bytesG_instance;
    pub const B_ShowD_bytearrayG_witness: *const B_ShowD_bytearray = &B_ShowD_bytearrayG_instance;
    pub const B_BoolD_bytearrayG_witness: *const B_BoolD_bytearray = &B_BoolD_bytearrayG_instance;
    pub const B_BoolD_listG_witness: *const B_BoolD_list = &B_BoolD_listG_instance;
    pub const B_BoolD_ilistG_witness: *const B_BoolD_ilist = &B_BoolD_ilistG_instance;
    pub const B_ShowD_BaseExceptionG_witness: *const B_ShowD_BaseException = &B_ShowD_BaseExceptionG_instance;
    pub const B_ShowD_ExceptionG_witness: *const B_ShowD_Exception = &B_ShowD_ExceptionG_instance;
    pub const B_ShowD_IndexErrorG_witness: *const B_ShowD_IndexError = &B_ShowD_IndexErrorG_instance;
    pub const B_ShowD_KeyErrorG_witness: *const B_ShowD_KeyError = &B_ShowD_KeyErrorG_instance;
    pub const B_ShowD_FileNotFoundErrorG_witness: *const B_ShowD_FileNotFoundError = &B_ShowD_FileNotFoundErrorG_instance;
    pub const B_ShowD_valueG_witness: *const B_ShowD_value = &B_ShowD_valueG_instance;
    pub const B_BoolD_valueG_witness: *const B_BoolD_value = &B_BoolD_valueG_instance;
    pub const B_ShowD_objectG_witness: *const B_ShowD_object = &B_ShowD_objectG_instance;
    pub const B_BoolD_objectG_witness: *const B_BoolD_object = &B_BoolD_objectG_instance;
    pub const B_HashableD_bytesG_witness: *const B_HashableD_bytes = &B_HashableD_bytesG_instance;
    pub const B_MutIndexedD_arrayD_intG_witness: *const B_MutIndexedD_array = &B_MutIndexedD_arrayD_intG_instance;
    pub const B_MutIndexedD_arrayD_floatG_witness: *const B_MutIndexedD_array = &B_MutIndexedD_arrayD_floatG_instance;
    pub const B_CollectionD_arrayD_intG_witness: *const B_CollectionD_array = &B_CollectionD_arrayD_intG_instance;
    pub const B_CollectionD_arrayD_floatG_witness: *const B_CollectionD_array = &B_CollectionD_arrayD_floatG_instance;
    pub const B_ContainerD_arrayD_intG_witness: *const B_ContainerD_array = &B_ContainerD_arrayD_intG_instance;
    pub const B_ContainerD_arrayD_floatG_witness: *const B_ContainerD_array = &B_ContainerD_arrayD_floatG_instance;
    pub const B_MutIndexedD_bitarrayG_witness: *const B_MutIndexedD_bitarray = &B_MutIndexedD_bitarrayG_instance;
    pub const B_ContainerD_bitarrayG_witness: *const B_ContainerD_bitarray = &B_ContainerD_bitarrayG_instance;
    pub const B_LogicalD_bitarrayG_witness: *const B_LogicalD_bitarray = &B_LogicalD_bitarrayG_instance;
    pub const B_SetD_bitsetG_witness: *const B_SetD_bitset = &B_SetD_bitsetG_instance;
    pub const B_TimesD_bytesG_witness: *const B_TimesD_bytes = &B_TimesD_bytesG_instance;
    pub const B_ContainerD_bytesG_witness: *const B_ContainerD_bytes = &B_ContainerD_bytesG_instance;
    pub const B_ISliceableD_bytesG_witness: *const B_ISliceableD_bytes = &B_ISliceableD_bytesG_instance;
    pub const B_OrdD_bytesG_witness: *const B_OrdD_bytes = &B_OrdD_bytesG_instance;
    pub const B_ContainerD_bytearrayG_witness: *const B_ContainerD_bytearray = &B_ContainerD_bytearrayG_instance;
    pub const B_TimesD_SequenceD_bytearrayG_witness: *const B_TimesD_SequenceD_bytearray = &B_TimesD_SequenceD_bytearrayG_instance;
    pub const B_CollectionD_SequenceD_bytearrayG_witness: *const B_CollectionD_SequenceD_bytearray = &B_CollectionD_SequenceD_bytearrayG_instance;
    pub const B_SequenceD_bytearrayG_witness: *const B_SequenceD_bytearray = &B_SequenceD_bytearrayG_instance;
    pub const B_OrdD_bytearrayG_witness: *const B_OrdD_bytearray = &B_OrdD_bytearrayG_instance;
    pub const B_HashableD_strG_witness: *const B_HashableD_str = &B_HashableD_strG_instance;
    pub const B_TimesD_strG_witness: *const B_TimesD_str = &B_TimesD_strG_instance;
    pub const B_ISliceableD_strG_witness: *const B_ISliceableD_str = &B_ISliceableD_strG_instance;
    pub const B_ContainerD_strG_witness: *const B_ContainerD_str = &B_ContainerD_strG_instance;
    pub const B_OrdD_strG_witness: *const B_OrdD_str = &B_OrdD_strG_instance;
    pub const B_IterableD_IteratorG_witness: *const B_IterableD_Iterator = &B_IterableD_IteratorG_instance;
    pub const B_TimesD_SequenceD_listG_witness: *const B_TimesD_SequenceD_list = &B_TimesD_SequenceD_listG_instance;
    pub const B_CollectionD_SequenceD_listG_witness: *const B_CollectionD_SequenceD_list = &B_CollectionD_SequenceD_listG_instance;
    pub const B_SequenceD_listG_witness: *const B_SequenceD_list = &B_SequenceD_listG_instance;
    pub const B_FreezeD_listG_witness: *const B_FreezeD_list = &B_FreezeD_listG_instance;
    pub const B_TimesD_ISequenceD_ilistG_witness: *const B_TimesD_ISequenceD_ilist = &B_TimesD_ISequenceD_ilistG_instance;
    pub const B_CollectionD_ISequenceD_ilistG_witness: *const B_CollectionD_ISequenceD_ilist = &B_CollectionD_ISequenceD_ilistG_instance;
    pub const B_ISequenceD_ilistG_witness: *const B_ISequenceD_ilist = &B_ISequenceD_ilistG_instance;
    pub const B_HashableD_complexG_witness: *const B_HashableD_complex = &B_HashableD_complexG_instance;
    pub const B_EqD_complexG_witness: *const B_EqD_complex = &B_EqD_complexG_instance;
    pub const B_EqD_cptrG_witness: *const B_EqD_cptr = &B_EqD_cptrG_instance;
    pub const B_DivD_complexG_witness: *const B_DivD_complex = &B_DivD_complexG_instance;
    pub const B_MinusD_NumberD_complexG_witness: *const B_MinusD_NumberD_complex = &B_MinusD_NumberD_complexG_instance;
    pub const B_NumberD_complexG_witness: *const B_NumberD_complex = &B_NumberD_complexG_instance;
    pub const B_HashableD_floatG_witness: *const B_HashableD_float = &B_HashableD_floatG_instance;
    pub const B_ArrayElementD_floatG_witness: *const B_ArrayElementD_float = &B_ArrayElementD_floatG_instance;
    pub const B_OrdD_floatG_witness: *const B_OrdD_float = &B_OrdD_floatG_instance;
    pub const B_DivD_floatG_witness: *const B_DivD_float = &B_DivD_floatG_instance;
    pub const B_MinusD_RealFloatD_floatG_witness: *const B_MinusD_RealFloatD_float = &B_MinusD_RealFloatD_floatG_instance;
    pub const B_RealFloatD_floatG_witness: *const B_RealFloatD_float = &B_RealFloatD_floatG_instance;
    pub const B_HashableD_u1G_witness: *const B_HashableD_u1 = &B_HashableD_u1G_instance;
    pub const B_OrdD_u1G_witness: *const B_OrdD_u1 = &B_OrdD_u1G_instance;
    pub const B_DivD_u1G_witness: *const B_DivD_u1 = &B_DivD_u1G_instance;
    pub const B_LogicalD_IntegralD_u1G_witness: *const B_LogicalD_IntegralD_u1 = &B_LogicalD_IntegralD_u1G_instance;
    pub const B_MinusD_IntegralD_u1G_witness: *const B_MinusD_IntegralD_u1 = &B_MinusD_IntegralD_u1G_instance;
    pub const B_IntegralD_u1G_witness: *const B_IntegralD_u1 = &B_IntegralD_u1G_instance;
    pub const B_HashableD_u8G_witness: *const B_HashableD_u8 = &B_HashableD_u8G_instance;
    pub const B_OrdD_u8G_witness: *const B_OrdD_u8 = &B_OrdD_u8G_instance;
    pub const B_DivD_u8G_witness: *const B_DivD_u8 = &B_DivD_u8G_instance;
    pub const B_LogicalD_IntegralD_u8G_witness: *const B_LogicalD_IntegralD_u8 = &B_LogicalD_IntegralD_u8G_instance;
    pub const B_MinusD_IntegralD_u8G_witness: *const B_MinusD_IntegralD_u8 = &B_MinusD_IntegralD_u8G_instance;
    pub const B_IntegralD_u8G_witness: *const B_IntegralD_u8 = &B_IntegralD_u8G_instance;
    pub const B_HashableD_u16G_witness: *const B_HashableD_u16 = &B_HashableD_u16G_instance;
    pub const B_OrdD_u16G_witness: *const B_OrdD_u16 = &B_OrdD_u16G_instance;
    pub const B_DivD_u16G_witness: *const B_DivD_u16 = &B_DivD_u16G_instance;
    pub const B_LogicalD_IntegralD_u16G_witness: *const B_LogicalD_IntegralD_u16 = &B_LogicalD_IntegralD_u16G_instance;
    pub const B_MinusD_IntegralD_u16G_witness: *const B_MinusD_IntegralD_u16 = &B_MinusD_IntegralD_u16G_instance;
    pub const B_IntegralD_u16G_witness: *const B_IntegralD_u16 = &B_IntegralD_u16G_instance;
    pub const B_HashableD_u32G_witness: *const B_HashableD_u32 = &B_HashableD_u32G_instance;
    pub const B_OrdD_u32G_witness: *const B_OrdD_u32 = &B_OrdD_u32G_instance;
    pub const B_DivD_u32G_witness: *const B_DivD_u32 = &B_DivD_u32G_instance;
    pub const B_LogicalD_IntegralD_u32G_witness: *const B_LogicalD_IntegralD_u32 = &B_LogicalD_IntegralD_u32G_instance;
    pub const B_MinusD_IntegralD_u32G_witness: *const B_MinusD_IntegralD_u32 = &B_MinusD_IntegralD_u32G_instance;
    pub const B_IntegralD_u32G_witness: *const B_IntegralD_u32 = &B_IntegralD_u32G_instance;
    pub const B_HashableD_u64G_witness: *const B_HashableD_u64 = &B_HashableD_u64G_instance;
    pub const B_OrdD_u64G_witness: *const B_OrdD_u64 = &B_OrdD_u64G_instance;
    pub const B_DivD_u64G_witness: *const B_DivD_u64 = &B_DivD_u64G_instance;
    pub const B_LogicalD_IntegralD_u64G_witness: *const B_LogicalD_IntegralD_u64 = &B_LogicalD_IntegralD_u64G_instance;
    pub const B_MinusD_IntegralD_u64G_witness: *const B_MinusD_IntegralD_u64 = &B_MinusD_IntegralD_u64G_instance;
    pub const B_IntegralD_u64G_witness: *const B_IntegralD_u64 = &B_IntegralD_u64G_instance;
    pub const B_HashableD_i16G_witness: *const B_HashableD_i16 = &B_HashableD_i16G_instance;
    pub const B_OrdD_i16G_witness: *const B_OrdD_i16 = &B_OrdD_i16G_instance;
    pub const B_DivD_i16G_witness: *const B_DivD_i16 = &B_DivD_i16G_instance;
    pub const B_LogicalD_IntegralD_i16G_witness: *const B_LogicalD_IntegralD_i16 = &B_LogicalD_IntegralD_i16G_instance;
    pub const B_MinusD_IntegralD_i16G_witness: *const B_MinusD_IntegralD_i16 = &B_MinusD_IntegralD_i16G_instance;
    pub const B_IntegralD_i16G_witness: *const B_IntegralD_i16 = &B_IntegralD_i16G_instance;
    pub const B_HashableD_i32G_witness: *const B_HashableD_i32 = &B_HashableD_i32G_instance;
    pub const B_OrdD_i32G_witness: *const B_OrdD_i32 = &B_OrdD_i32G_instance;
    pub const B_DivD_i32G_witness: *const B_DivD_i32 = &B_DivD_i32G_instance;
    pub const B_LogicalD_IntegralD_i32G_witness: *const B_LogicalD_IntegralD_i32 = &B_LogicalD_IntegralD_i32G_instance;
    pub const B_MinusD_IntegralD_i32G_witness: *const B_MinusD_IntegralD_i32 = &B_MinusD_IntegralD_i32G_instance;
    pub const B_IntegralD_i32G_witness: *const B_IntegralD_i32 = &B_IntegralD_i32G_instance;
    pub const B_HashableD_i8G_witness: *const B_HashableD_i8 = &B_HashableD_i8G_instance;
    pub const B_OrdD_i8G_witness: *const B_OrdD_i8 = &B_OrdD_i8G_instance;
    pub const B_DivD_i8G_witness: *const B_DivD_i8 = &B_DivD_i8G_instance;
    pub const B_LogicalD_IntegralD_i8G_witness: *const B_LogicalD_IntegralD_i8 = &B_LogicalD_IntegralD_i8G_instance;
    pub const B_MinusD_IntegralD_i8G_witness: *const B_MinusD_IntegralD_i8 = &B_MinusD_IntegralD_i8G_instance;
    pub const B_IntegralD_i8G_witness: *const B_IntegralD_i8 = &B_IntegralD_i8G_instance;
    pub const B_HashableD_intG_witness: *const B_HashableD_int = &B_HashableD_intG_instance;
    pub const B_ArrayElementD_intG_witness: *const B_ArrayElementD_int = &B_ArrayElementD_intG_instance;
    pub const B_OrdD_intG_witness: *const B_OrdD_int = &B_OrdD_intG_instance;
    pub const B_DivD_intG_witness: *const B_DivD_int = &B_DivD_intG_instance;
    pub const B_LogicalD_IntegralD_intG_witness: *const B_LogicalD_IntegralD_int = &B_LogicalD_IntegralD_intG_instance;
    pub const B_MinusD_IntegralD_intG_witness: *const B_MinusD_IntegralD_int = &B_MinusD_IntegralD_intG_instance;
    pub const B_IntegralD_intG_witness: *const B_IntegralD_int = &B_IntegralD_intG_instance;
    pub const B_HashableD_bigintG_witness: *const B_HashableD_bigint = &B_HashableD_bigintG_instance;
    pub const B_OrdD_bigintG_witness: *const B_OrdD_bigint = &B_OrdD_bigintG_instance;
    pub const B_DivD_bigintG_witness: *const B_DivD_bigint = &B_DivD_bigintG_instance;
    pub const B_LogicalD_IntegralD_bigintG_witness: *const B_LogicalD_IntegralD_bigint = &B_LogicalD_IntegralD_bigintG_instance;
    pub const B_MinusD_IntegralD_bigintG_witness: *const B_MinusD_IntegralD_bigint = &B_MinusD_IntegralD_bigintG_instance;
    pub const B_IntegralD_bigintG_witness: *const B_IntegralD_bigint = &B_IntegralD_bigintG_instance;
    pub const B_HashableD_boolG_witness: *const B_HashableD_bool = &B_HashableD_boolG_instance;
    pub const B_RandomD_EnvRandomG_witness: *const B_RandomD_EnvRandom = &B_RandomD_EnvRandomG_instance;
    pub const B_OrdD_listD_bytesG_witness: *const B_OrdD_list = &B_OrdD_listD_bytesG_instance;
    pub const B_MappingD_dictD_strG_witness: *const B_MappingD_dict = &B_MappingD_dictD_strG_instance;
    pub const B_MappingD_dictD_intG_witness: *const B_MappingD_dict = &B_MappingD_dictD_intG_instance;
    pub const B_MappingD_dictD_u64G_witness: *const B_MappingD_dict = &B_MappingD_dictD_u64G_instance;
    pub const B_MappingD_dictD_bytesG_witness: *const B_MappingD_dict = &B_MappingD_dictD_bytesG_instance;
    pub const B_SetD_SetD_strG_witness: *const B_SetD_set = &B_SetD_setD_strG_instance;
    pub const B_SetD_SetD_intG_witness: *const B_SetD_set = &B_SetD_setD_intG_instance;
    pub const B_SetD_SetD_u64G_witness: *const B_SetD_set = &B_SetD_setD_u64G_instance;
    pub const B_SetD_SetD_bytesG_witness: *const B_SetD_set = &B_SetD_setD_bytesG_instance;
};

// The witness objects that C and other Zig files name
pub const c_exports = .{
    .{ "", witnesses },
    .{ "B_ShowD_BaseExceptionG_instance", &B_ShowD_BaseExceptionG_instance },
    .{ "B_CollectionD_SequenceD_listG_instance", &B_CollectionD_SequenceD_listG_instance },
    .{ "B_CollectionD_ISequenceD_ilistG_instance", &B_CollectionD_ISequenceD_ilistG_instance },
};

comptime {
    common.exportAll(@This());
}
