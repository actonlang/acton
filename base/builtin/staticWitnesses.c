// Each object below stands in for the witness that __init__ of its class
// would build, so its initializer must set every field. Leaving out a field
// is a compile error, and an object that is declared but not defined is a
// link error.
#pragma clang diagnostic push
#pragma clang diagnostic error "-Wmissing-field-initializers"

extern struct B_HashableD_bytes B_HashableD_bytesG_instance;
extern struct B_MutIndexedD_array B_MutIndexedD_arrayD_intG_instance;
extern struct B_MutIndexedD_array B_MutIndexedD_arrayD_floatG_instance;
extern struct B_ContainerD_array B_ContainerD_arrayD_intG_instance;
extern struct B_ContainerD_array B_ContainerD_arrayD_floatG_instance;
extern struct B_MutIndexedD_bitarray B_MutIndexedD_bitarrayG_instance;
extern struct B_ContainerD_bitarray B_ContainerD_bitarrayG_instance;
extern struct B_LogicalD_bitarray B_LogicalD_bitarrayG_instance;
extern struct B_SetD_bitset B_SetD_bitsetG_instance;
extern struct B_OrdD_SetD_bitset B_OrdD_SetD_bitsetG_instance;
extern struct B_LogicalD_SetD_bitset B_LogicalD_SetD_bitsetG_instance;
extern struct B_MinusD_SetD_bitset B_MinusD_SetD_bitsetG_instance;
extern struct B_TimesD_bytes B_TimesD_bytesG_instance;
extern struct B_ContainerD_bytes B_ContainerD_bytesG_instance;
extern struct B_ISliceableD_bytes B_ISliceableD_bytesG_instance;
extern struct B_OrdD_bytes B_OrdD_bytesG_instance;
extern struct B_ContainerD_bytearray B_ContainerD_bytearrayG_instance;
extern struct B_TimesD_SequenceD_bytearray B_TimesD_SequenceD_bytearrayG_instance;
extern struct B_CollectionD_SequenceD_bytearray B_CollectionD_SequenceD_bytearrayG_instance;
extern struct B_SliceableD_SequenceD_bytearray B_SliceableD_SequenceD_bytearrayG_instance;
extern struct B_IndexedD_SliceableD_SequenceD_bytearray B_IndexedD_SliceableD_SequenceD_bytearrayG_instance;
extern struct B_SequenceD_bytearray B_SequenceD_bytearrayG_instance;
extern struct B_OrdD_bytearray B_OrdD_bytearrayG_instance;
extern struct B_HashableD_str B_HashableD_strG_instance;
extern struct B_TimesD_str B_TimesD_strG_instance;
extern struct B_ISliceableD_str B_ISliceableD_strG_instance;
extern struct B_ContainerD_str B_ContainerD_strG_instance;
extern struct B_OrdD_str B_OrdD_strG_instance;
// struct B_IterableD_range B_IterableD_rangeG_instance;
extern struct B_IterableD_Iterator B_IterableD_IteratorG_instance;
extern struct B_TimesD_SequenceD_list B_TimesD_SequenceD_listG_instance;
extern struct B_CollectionD_SequenceD_list B_CollectionD_SequenceD_listG_instance;
extern struct B_SliceableD_SequenceD_list B_SliceableD_SequenceD_listG_instance;
extern struct B_IndexedD_SliceableD_SequenceD_list B_IndexedD_SliceableD_SequenceD_listG_instance;
extern struct B_SequenceD_list B_SequenceD_listG_instance;
extern struct B_FreezeD_list B_FreezeD_listG_instance;
extern struct B_TimesD_ISequenceD_ilist B_TimesD_ISequenceD_ilistG_instance;
extern struct B_CollectionD_ISequenceD_ilist B_CollectionD_ISequenceD_ilistG_instance;
extern struct B_ISequenceD_ilist B_ISequenceD_ilistG_instance;
extern struct B_HashableD_complex B_HashableD_complexG_instance;
extern struct B_EqD_complex B_EqD_complexG_instance;
extern struct B_EqD_cptr B_EqD_cptrG_instance;
extern struct B_DivD_complex B_DivD_complexG_instance;
extern struct B_MinusD_NumberD_complex B_MinusD_NumberD_complexG_instance;
extern struct B_NumberD_complex B_NumberD_complexG_instance;
extern struct B_HashableD_float B_HashableD_floatG_instance;
extern struct B_ArrayElementD_float B_ArrayElementD_floatG_instance;
extern struct B_OrdD_float B_OrdD_floatG_instance;
extern struct B_DivD_float B_DivD_floatG_instance;
extern struct B_MinusD_RealFloatD_float B_MinusD_RealFloatD_floatG_instance;
extern struct B_RealFloatD_float B_RealFloatD_floatG_instance;
extern struct B_HashableD_u1 B_HashableD_u1G_instance;
extern struct B_OrdD_u1 B_OrdD_u1G_instance;
extern struct B_DivD_u1 B_DivD_u1G_instance;
extern struct B_LogicalD_IntegralD_u1 B_LogicalD_IntegralD_u1G_instance;
extern struct B_MinusD_IntegralD_u1 B_MinusD_IntegralD_u1G_instance;
extern struct B_IntegralD_u1 B_IntegralD_u1G_instance;
extern struct B_HashableD_u8 B_HashableD_u8G_instance;
extern struct B_OrdD_u8 B_OrdD_u8G_instance;
extern struct B_DivD_u8 B_DivD_u8G_instance;
extern struct B_LogicalD_IntegralD_u8 B_LogicalD_IntegralD_u8G_instance;
extern struct B_MinusD_IntegralD_u8 B_MinusD_IntegralD_u8G_instance;
extern struct B_IntegralD_u8 B_IntegralD_u8G_instance;
extern struct B_HashableD_u16 B_HashableD_u16G_instance;
extern struct B_OrdD_u16 B_OrdD_u16G_instance;
extern struct B_DivD_u16 B_DivD_u16G_instance;
extern struct B_LogicalD_IntegralD_u16 B_LogicalD_IntegralD_u16G_instance;
extern struct B_MinusD_IntegralD_u16 B_MinusD_IntegralD_u16G_instance;
extern struct B_IntegralD_u16 B_IntegralD_u16G_instance;
extern struct B_HashableD_u32 B_HashableD_u32G_instance;
extern struct B_OrdD_u32 B_OrdD_u32G_instance;
extern struct B_DivD_u32 B_DivD_u32G_instance;
extern struct B_LogicalD_IntegralD_u32 B_LogicalD_IntegralD_u32G_instance;
extern struct B_MinusD_IntegralD_u32 B_MinusD_IntegralD_u32G_instance;
extern struct B_IntegralD_u32 B_IntegralD_u32G_instance;
extern struct B_HashableD_u64 B_HashableD_u64G_instance;
extern struct B_OrdD_u64 B_OrdD_u64G_instance;
extern struct B_DivD_u64 B_DivD_u64G_instance;
extern struct B_LogicalD_IntegralD_u64 B_LogicalD_IntegralD_u64G_instance;
extern struct B_MinusD_IntegralD_u64 B_MinusD_IntegralD_u64G_instance;
extern struct B_IntegralD_u64 B_IntegralD_u64G_instance;
extern struct B_HashableD_i8 B_HashableD_i8G_instance;
extern struct B_OrdD_i8 B_OrdD_i8G_instance;
extern struct B_DivD_i8 B_DivD_i8G_instance;
extern struct B_LogicalD_IntegralD_i8 B_LogicalD_IntegralD_i8G_instance;
extern struct B_MinusD_IntegralD_i8 B_MinusD_IntegralD_i8G_instance;
extern struct B_IntegralD_i8 B_IntegralD_i8G_instance;
extern struct B_HashableD_i16 B_HashableD_i16G_instance;
extern struct B_OrdD_i16 B_OrdD_i16G_instance;
extern struct B_DivD_i16 B_DivD_i16G_instance;
extern struct B_LogicalD_IntegralD_i16 B_LogicalD_IntegralD_i16G_instance;
extern struct B_MinusD_IntegralD_i16 B_MinusD_IntegralD_i16G_instance;
extern struct B_IntegralD_i16 B_IntegralD_i16G_instance;
extern struct B_HashableD_i32 B_HashableD_i32G_instance;
extern struct B_OrdD_i32 B_OrdD_i32G_instance;
extern struct B_DivD_i32 B_DivD_i32G_instance;
extern struct B_LogicalD_IntegralD_i32 B_LogicalD_IntegralD_i32G_instance;
extern struct B_MinusD_IntegralD_i32 B_MinusD_IntegralD_i32G_instance;
extern struct B_IntegralD_i32 B_IntegralD_i32G_instance;
extern struct B_HashableD_int B_HashableD_intG_instance;
extern struct B_ArrayElementD_int B_ArrayElementD_intG_instance;
extern struct B_OrdD_int B_OrdD_intG_instance;
extern struct B_DivD_int B_DivD_intG_instance;
extern struct B_LogicalD_IntegralD_int B_LogicalD_IntegralD_intG_instance;
extern struct B_MinusD_IntegralD_int B_MinusD_IntegralD_intG_instance;
extern struct B_IntegralD_int B_IntegralD_intG_instance;
extern struct B_HashableD_bigint B_HashableD_bigintG_instance;
extern struct B_OrdD_bigint B_OrdD_bigintG_instance;
extern struct B_DivD_bigint B_DivD_bigintG_instance;
extern struct B_LogicalD_IntegralD_bigint B_LogicalD_IntegralD_bigintG_instance;
extern struct B_MinusD_IntegralD_bigint B_MinusD_IntegralD_bigintG_instance;
extern struct B_IntegralD_bigint B_IntegralD_bigintG_instance;
extern struct B_HashableD_bool B_HashableD_boolG_instance;
extern struct B_RandomD_EnvRandom B_RandomD_EnvRandomG_instance;
struct B_ShowD_int B_ShowD_intG_instance = {&B_ShowD_intG_methods};
struct B_BoolD_int B_BoolD_intG_instance = {&B_BoolD_intG_methods};
struct B_ShowD_i32 B_ShowD_i32G_instance = {&B_ShowD_i32G_methods};
struct B_BoolD_i32 B_BoolD_i32G_instance = {&B_BoolD_i32G_methods};
struct B_ShowD_i16 B_ShowD_i16G_instance = {&B_ShowD_i16G_methods};
struct B_BoolD_i16 B_BoolD_i16G_instance = {&B_BoolD_i16G_methods};
struct B_ShowD_i8 B_ShowD_i8G_instance = {&B_ShowD_i8G_methods};
struct B_BoolD_i8 B_BoolD_i8G_instance = {&B_BoolD_i8G_methods};
struct B_ShowD_u64 B_ShowD_u64G_instance = {&B_ShowD_u64G_methods};
struct B_BoolD_u64 B_BoolD_u64G_instance = {&B_BoolD_u64G_methods};
struct B_ShowD_u32 B_ShowD_u32G_instance = {&B_ShowD_u32G_methods};
struct B_BoolD_u32 B_BoolD_u32G_instance = {&B_BoolD_u32G_methods};
struct B_ShowD_u16 B_ShowD_u16G_instance = {&B_ShowD_u16G_methods};
struct B_BoolD_u16 B_BoolD_u16G_instance = {&B_BoolD_u16G_methods};
struct B_ShowD_u8 B_ShowD_u8G_instance = {&B_ShowD_u8G_methods};
struct B_BoolD_u8 B_BoolD_u8G_instance = {&B_BoolD_u8G_methods};
struct B_ShowD_u1 B_ShowD_u1G_instance = {&B_ShowD_u1G_methods};
struct B_BoolD_u1 B_BoolD_u1G_instance = {&B_BoolD_u1G_methods};
struct B_ShowD_bigint B_ShowD_bigintG_instance = {&B_ShowD_bigintG_methods};
struct B_BoolD_bigint B_BoolD_bigintG_instance = {&B_BoolD_bigintG_methods};
struct B_ShowD_float B_ShowD_floatG_instance = {&B_ShowD_floatG_methods};
struct B_BoolD_float B_BoolD_floatG_instance = {&B_BoolD_floatG_methods};
struct B_ShowD_bool B_ShowD_boolG_instance = {&B_ShowD_boolG_methods};
struct B_BoolD_bool B_BoolD_boolG_instance = {&B_BoolD_boolG_methods};
struct B_ShowD_complex B_ShowD_complexG_instance = {&B_ShowD_complexG_methods};
struct B_BoolD_complex B_BoolD_complexG_instance = {&B_BoolD_complexG_methods};
struct B_ShowD_cptr B_ShowD_cptrG_instance = {&B_ShowD_cptrG_methods};
struct B_ShowD_slice B_ShowD_sliceG_instance = {&B_ShowD_sliceG_methods};
struct B_BoolD_slice B_BoolD_sliceG_instance = {&B_BoolD_sliceG_methods};
struct B_ShowD_range B_ShowD_rangeG_instance = {&B_ShowD_rangeG_methods};
struct B_BoolD_range B_BoolD_rangeG_instance = {&B_BoolD_rangeG_methods};
struct B_ShowD_hasher B_ShowD_hasherG_instance = {&B_ShowD_hasherG_methods};
struct B_BoolD_hasher B_BoolD_hasherG_instance = {&B_BoolD_hasherG_methods};
struct B_ShowD_bitarray B_ShowD_bitarrayG_instance = {&B_ShowD_bitarrayG_methods};
struct B_BoolD_bitarray B_BoolD_bitarrayG_instance = {&B_BoolD_bitarrayG_methods};
struct B_ShowD_bitset B_ShowD_bitsetG_instance = {&B_ShowD_bitsetG_methods};
struct B_BoolD_bitset B_BoolD_bitsetG_instance = {&B_BoolD_bitsetG_methods};
struct B_ShowD_str B_ShowD_strG_instance = {&B_ShowD_strG_methods};
struct B_BoolD_str B_BoolD_strG_instance = {&B_BoolD_strG_methods};
struct B_ShowD_bytes B_ShowD_bytesG_instance = {&B_ShowD_bytesG_methods};
struct B_BoolD_bytes B_BoolD_bytesG_instance = {&B_BoolD_bytesG_methods};
struct B_ShowD_bytearray B_ShowD_bytearrayG_instance = {&B_ShowD_bytearrayG_methods};
struct B_BoolD_bytearray B_BoolD_bytearrayG_instance = {&B_BoolD_bytearrayG_methods};
struct B_BoolD_list B_BoolD_listG_instance = {&B_BoolD_listG_methods};
struct B_BoolD_ilist B_BoolD_ilistG_instance = {&B_BoolD_ilistG_methods};
struct B_ShowD_BaseException B_ShowD_BaseExceptionG_instance = {&B_ShowD_BaseExceptionG_methods};
struct B_ShowD_Exception B_ShowD_ExceptionG_instance = {&B_ShowD_ExceptionG_methods};
struct B_ShowD_IndexError B_ShowD_IndexErrorG_instance = {&B_ShowD_IndexErrorG_methods};
struct B_ShowD_KeyError B_ShowD_KeyErrorG_instance = {&B_ShowD_KeyErrorG_methods};
struct B_ShowD_FileNotFoundError B_ShowD_FileNotFoundErrorG_instance = {&B_ShowD_FileNotFoundErrorG_methods};
struct B_ShowD_value B_ShowD_valueG_instance = {&B_ShowD_valueG_methods};
struct B_BoolD_value B_BoolD_valueG_instance = {&B_BoolD_valueG_methods};
struct B_ShowD_object B_ShowD_objectG_instance = {&B_ShowD_objectG_methods};
struct B_BoolD_object B_BoolD_objectG_instance = {&B_BoolD_objectG_methods};
struct B_HashableD_bytes B_HashableD_bytesG_instance = {&B_HashableD_bytesG_methods};
struct B_TimesD_bytes B_TimesD_bytesG_instance = {&B_TimesD_bytesG_methods};
struct B_ContainerD_bytes B_ContainerD_bytesG_instance = {&B_ContainerD_bytesG_methods, (B_Eq)&B_OrdD_intG_instance};
struct B_ISliceableD_bytes B_ISliceableD_bytesG_instance = {
    &B_ISliceableD_bytesG_methods,
    (B_Eq)&B_OrdD_intG_instance,
    (B_Show)&B_ShowD_intG_instance
};
struct B_OrdD_bytes B_OrdD_bytesG_instance = {&B_OrdD_bytesG_methods};
// The last two fields both hold the Collection witness of bytearray
// (Sequence[int]), which the forwarded __iter__, __len__ and __fromiter__ call.
struct B_ContainerD_bytearray B_ContainerD_bytearrayG_instance = {
    &B_ContainerD_bytearrayG_methods,
    (B_Eq)&B_OrdD_intG_instance,
    (B_Iterable)&B_CollectionD_SequenceD_bytearrayG_instance,
    (B_Collection)&B_CollectionD_SequenceD_bytearrayG_instance
};
struct B_TimesD_SequenceD_bytearray B_TimesD_SequenceD_bytearrayG_instance = {
    &B_TimesD_SequenceD_bytearrayG_methods,
    (B_ISequence)&B_SequenceD_bytearrayG_instance,
    (B_Sequence)&B_SequenceD_bytearrayG_instance
};
struct B_CollectionD_SequenceD_bytearray B_CollectionD_SequenceD_bytearrayG_instance = {
    &B_CollectionD_SequenceD_bytearrayG_methods,
    (B_ISequence)&B_SequenceD_bytearrayG_instance,
    (B_Sequence)&B_SequenceD_bytearrayG_instance
};
struct B_IndexedD_SliceableD_SequenceD_bytearray B_IndexedD_SliceableD_SequenceD_bytearrayG_instance = {
    &B_IndexedD_SliceableD_SequenceD_bytearrayG_methods,
    (B_Eq)&B_OrdD_intG_instance,
    (B_Show)&B_ShowD_intG_instance,
    (B_Eq)&B_OrdD_intG_instance,
    (B_Show)&B_ShowD_intG_instance,
    (B_Eq)&B_OrdD_intG_instance,
    (B_Show)&B_ShowD_intG_instance,
    (B_Sliceable)&B_SliceableD_SequenceD_bytearrayG_instance,
    (B_Sequence)&B_SequenceD_bytearrayG_instance
};
struct B_SliceableD_SequenceD_bytearray B_SliceableD_SequenceD_bytearrayG_instance = {
    &B_SliceableD_SequenceD_bytearrayG_methods,
    (B_Eq)&B_OrdD_intG_instance,
    (B_Show)&B_ShowD_intG_instance,
    (B_Indexed)&B_IndexedD_SliceableD_SequenceD_bytearrayG_instance,
    (B_Sequence)&B_SequenceD_bytearrayG_instance
};
struct B_SequenceD_bytearray B_SequenceD_bytearrayG_instance = {
    &B_SequenceD_bytearrayG_methods,
    (B_Eq)&B_OrdD_intG_instance,
    (B_Show)&B_ShowD_intG_instance,
    (B_Collection)&B_CollectionD_SequenceD_bytearrayG_instance,
    (B_Times)&B_TimesD_SequenceD_bytearrayG_instance,
    (B_Sliceable)&B_SliceableD_SequenceD_bytearrayG_instance
};
struct B_OrdD_bytearray B_OrdD_bytearrayG_instance = {&B_OrdD_bytearrayG_methods};
struct B_HashableD_str B_HashableD_strG_instance = {&B_HashableD_strG_methods};
struct B_TimesD_str B_TimesD_strG_instance = {&B_TimesD_strG_methods};
struct B_ISliceableD_str B_ISliceableD_strG_instance = {
    &B_ISliceableD_strG_methods,
    (B_Eq)&B_OrdD_intG_instance,
    (B_Show)&B_ShowD_intG_instance
};
struct B_ContainerD_str B_ContainerD_strG_instance = {&B_ContainerD_strG_methods, (B_Eq)&B_OrdD_strG_instance};
struct B_OrdD_str B_OrdD_strG_instance = {&B_OrdD_strG_methods};
//struct B_IterableD_range B_IterableD_rangeG_instance = {&B_IterableD_rangeG_methods};
struct B_IterableD_Iterator B_IterableD_IteratorG_instance = {&B_IterableD_IteratorG_methods};
struct B_TimesD_SequenceD_list B_TimesD_SequenceD_listG_instance = {
    &B_TimesD_SequenceD_listG_methods,
    (B_ISequence)&B_SequenceD_listG_instance,
    (B_Sequence)&B_SequenceD_listG_instance
};
struct B_CollectionD_SequenceD_list B_CollectionD_SequenceD_listG_instance = {
    &B_CollectionD_SequenceD_listG_methods,
    (B_ISequence)&B_SequenceD_listG_instance,
    (B_Sequence)&B_SequenceD_listG_instance
};
struct B_IndexedD_SliceableD_SequenceD_list B_IndexedD_SliceableD_SequenceD_listG_instance = {
    &B_IndexedD_SliceableD_SequenceD_listG_methods,
    (B_Eq)&B_OrdD_intG_instance,
    (B_Show)&B_ShowD_intG_instance,
    (B_Eq)&B_OrdD_intG_instance,
    (B_Show)&B_ShowD_intG_instance,
    (B_Eq)&B_OrdD_intG_instance,
    (B_Show)&B_ShowD_intG_instance,
    (B_Sliceable)&B_SliceableD_SequenceD_listG_instance,
    (B_Sequence)&B_SequenceD_listG_instance
};
struct B_SliceableD_SequenceD_list B_SliceableD_SequenceD_listG_instance = {
    &B_SliceableD_SequenceD_listG_methods,
    (B_Eq)&B_OrdD_intG_instance,
    (B_Show)&B_ShowD_intG_instance,
    (B_Indexed)&B_IndexedD_SliceableD_SequenceD_listG_instance,
    (B_Sequence)&B_SequenceD_listG_instance
};
struct B_SequenceD_list B_SequenceD_listG_instance = {
    &B_SequenceD_listG_methods,
    (B_Eq)&B_OrdD_intG_instance,
    (B_Show)&B_ShowD_intG_instance,
    (B_Collection)&B_CollectionD_SequenceD_listG_instance,
    (B_Times)&B_TimesD_SequenceD_listG_instance,
    (B_Sliceable)&B_SliceableD_SequenceD_listG_instance
};
struct B_FreezeD_list B_FreezeD_listG_instance = {&B_FreezeD_listG_methods};
struct B_TimesD_ISequenceD_ilist B_TimesD_ISequenceD_ilistG_instance = {
    &B_TimesD_ISequenceD_ilistG_methods,
    (B_ISequence)&B_ISequenceD_ilistG_instance
};
struct B_CollectionD_ISequenceD_ilist B_CollectionD_ISequenceD_ilistG_instance = {
    &B_CollectionD_ISequenceD_ilistG_methods,
    (B_ISequence)&B_ISequenceD_ilistG_instance
};
struct B_ISequenceD_ilist B_ISequenceD_ilistG_instance = {
    &B_ISequenceD_ilistG_methods,
    (B_Eq)&B_OrdD_intG_instance,
    (B_Show)&B_ShowD_intG_instance,
    (B_Collection)&B_CollectionD_ISequenceD_ilistG_instance,
    (B_Times)&B_TimesD_ISequenceD_ilistG_instance
};
struct B_HashableD_complex B_HashableD_complexG_instance = {&B_HashableD_complexG_methods};
struct B_EqD_complex B_EqD_complexG_instance = {&B_EqD_complexG_methods};
struct B_EqD_cptr B_EqD_cptrG_instance = {&B_EqD_cptrG_methods};
struct B_DivD_complex B_DivD_complexG_instance = {&B_DivD_complexG_methods};

struct B_MinusD_NumberD_complex B_MinusD_NumberD_complexG_instance = {&B_MinusD_NumberD_complexG_methods, (B_Number)&B_NumberD_complexG_instance};
struct B_NumberD_complex B_NumberD_complexG_instance = {&B_NumberD_complexG_methods, (B_Minus)&B_MinusD_NumberD_complexG_instance};
struct B_HashableD_float B_HashableD_floatG_instance = {&B_HashableD_floatG_methods};
struct B_ArrayElementD_float B_ArrayElementD_floatG_instance = {&B_ArrayElementD_floatG_methods};
struct B_OrdD_float B_OrdD_floatG_instance = {&B_OrdD_floatG_methods};
struct B_DivD_float B_DivD_floatG_instance = {&B_DivD_floatG_methods};
struct B_MinusD_RealFloatD_float B_MinusD_RealFloatD_floatG_instance = {
    &B_MinusD_RealFloatD_floatG_methods,
    (B_Number)&B_RealFloatD_floatG_instance,
    (B_Real)&B_RealFloatD_floatG_instance,
    (B_RealFloat)&B_RealFloatD_floatG_instance
};
struct B_RealFloatD_float B_RealFloatD_floatG_instance = {&B_RealFloatD_floatG_methods, (B_Minus)&B_MinusD_RealFloatD_floatG_instance};
struct B_HashableD_u1 B_HashableD_u1G_instance = {&B_HashableD_u1G_methods};
struct B_OrdD_u1 B_OrdD_u1G_instance = {&B_OrdD_u1G_methods};
struct B_DivD_u1 B_DivD_u1G_instance = {&B_DivD_u1G_methods};
struct B_LogicalD_IntegralD_u1 B_LogicalD_IntegralD_u1G_instance = {&B_LogicalD_IntegralD_u1G_methods, (B_Integral)&B_IntegralD_u1G_instance};
struct B_MinusD_IntegralD_u1 B_MinusD_IntegralD_u1G_instance = {
    &B_MinusD_IntegralD_u1G_methods,
    (B_Number)&B_IntegralD_u1G_instance,
    (B_Real)&B_IntegralD_u1G_instance,
    (B_Rational)&B_IntegralD_u1G_instance,
    (B_Integral)&B_IntegralD_u1G_instance
};
struct B_IntegralD_u1 B_IntegralD_u1G_instance = {&B_IntegralD_u1G_methods, (B_Minus)&B_MinusD_IntegralD_u1G_instance, (B_Logical)&B_LogicalD_IntegralD_u1G_instance};

struct B_HashableD_u8 B_HashableD_u8G_instance = {&B_HashableD_u8G_methods};
struct B_OrdD_u8 B_OrdD_u8G_instance = {&B_OrdD_u8G_methods};
struct B_DivD_u8 B_DivD_u8G_instance = {&B_DivD_u8G_methods};
struct B_LogicalD_IntegralD_u8 B_LogicalD_IntegralD_u8G_instance = {&B_LogicalD_IntegralD_u8G_methods, (B_Integral)&B_IntegralD_u8G_instance};
struct B_MinusD_IntegralD_u8 B_MinusD_IntegralD_u8G_instance = {
    &B_MinusD_IntegralD_u8G_methods,
    (B_Number)&B_IntegralD_u8G_instance,
    (B_Real)&B_IntegralD_u8G_instance,
    (B_Rational)&B_IntegralD_u8G_instance,
    (B_Integral)&B_IntegralD_u8G_instance
};
struct B_IntegralD_u8 B_IntegralD_u8G_instance = {&B_IntegralD_u8G_methods, (B_Minus)&B_MinusD_IntegralD_u8G_instance, (B_Logical)&B_LogicalD_IntegralD_u8G_instance};
struct B_HashableD_u16 B_HashableD_u16G_instance = {&B_HashableD_u16G_methods};
struct B_OrdD_u16 B_OrdD_u16G_instance = {&B_OrdD_u16G_methods};
struct B_DivD_u16 B_DivD_u16G_instance = {&B_DivD_u16G_methods};
struct B_LogicalD_IntegralD_u16 B_LogicalD_IntegralD_u16G_instance = {&B_LogicalD_IntegralD_u16G_methods, (B_Integral)&B_IntegralD_u16G_instance};
struct B_MinusD_IntegralD_u16 B_MinusD_IntegralD_u16G_instance = {
    &B_MinusD_IntegralD_u16G_methods,
    (B_Number)&B_IntegralD_u16G_instance,
    (B_Real)&B_IntegralD_u16G_instance,
    (B_Rational)&B_IntegralD_u16G_instance,
    (B_Integral)&B_IntegralD_u16G_instance
};
struct B_IntegralD_u16 B_IntegralD_u16G_instance = {&B_IntegralD_u16G_methods, (B_Minus)&B_MinusD_IntegralD_u16G_instance, (B_Logical)&B_LogicalD_IntegralD_u16G_instance};
struct B_HashableD_u32 B_HashableD_u32G_instance = {&B_HashableD_u32G_methods};
struct B_OrdD_u32 B_OrdD_u32G_instance = {&B_OrdD_u32G_methods};
struct B_DivD_u32 B_DivD_u32G_instance = {&B_DivD_u32G_methods};
struct B_LogicalD_IntegralD_u32 B_LogicalD_IntegralD_u32G_instance = {&B_LogicalD_IntegralD_u32G_methods, (B_Integral)&B_IntegralD_u32G_instance};
struct B_MinusD_IntegralD_u32 B_MinusD_IntegralD_u32G_instance = {
    &B_MinusD_IntegralD_u32G_methods,
    (B_Number)&B_IntegralD_u32G_instance,
    (B_Real)&B_IntegralD_u32G_instance,
    (B_Rational)&B_IntegralD_u32G_instance,
    (B_Integral)&B_IntegralD_u32G_instance
};
struct B_IntegralD_u32 B_IntegralD_u32G_instance = {&B_IntegralD_u32G_methods, (B_Minus)&B_MinusD_IntegralD_u32G_instance, (B_Logical)&B_LogicalD_IntegralD_u32G_instance};
struct B_HashableD_u64 B_HashableD_u64G_instance = {&B_HashableD_u64G_methods};
struct B_OrdD_u64 B_OrdD_u64G_instance = {&B_OrdD_u64G_methods};
struct B_DivD_u64 B_DivD_u64G_instance = {&B_DivD_u64G_methods};
struct B_LogicalD_IntegralD_u64 B_LogicalD_IntegralD_u64G_instance = {&B_LogicalD_IntegralD_u64G_methods, (B_Integral)&B_IntegralD_u64G_instance};
struct B_MinusD_IntegralD_u64 B_MinusD_IntegralD_u64G_instance = {
    &B_MinusD_IntegralD_u64G_methods,
    (B_Number)&B_IntegralD_u64G_instance,
    (B_Real)&B_IntegralD_u64G_instance,
    (B_Rational)&B_IntegralD_u64G_instance,
    (B_Integral)&B_IntegralD_u64G_instance
};
struct B_IntegralD_u64 B_IntegralD_u64G_instance = {&B_IntegralD_u64G_methods, (B_Minus)&B_MinusD_IntegralD_u64G_instance, (B_Logical)&B_LogicalD_IntegralD_u64G_instance};
struct B_HashableD_i8 B_HashableD_i8G_instance = {&B_HashableD_i8G_methods};
struct B_OrdD_i8 B_OrdD_i8G_instance = {&B_OrdD_i8G_methods};
struct B_DivD_i8 B_DivD_i8G_instance = {&B_DivD_i8G_methods};
struct B_LogicalD_IntegralD_i8 B_LogicalD_IntegralD_i8G_instance = {&B_LogicalD_IntegralD_i8G_methods, (B_Integral)&B_IntegralD_i8G_instance};
struct B_MinusD_IntegralD_i8 B_MinusD_IntegralD_i8G_instance = {
    &B_MinusD_IntegralD_i8G_methods,
    (B_Number)&B_IntegralD_i8G_instance,
    (B_Real)&B_IntegralD_i8G_instance,
    (B_Rational)&B_IntegralD_i8G_instance,
    (B_Integral)&B_IntegralD_i8G_instance
};
struct B_IntegralD_i8 B_IntegralD_i8G_instance = {&B_IntegralD_i8G_methods, (B_Minus)&B_MinusD_IntegralD_i8G_instance, (B_Logical)&B_LogicalD_IntegralD_i8G_instance};
struct B_HashableD_i16 B_HashableD_i16G_instance = {&B_HashableD_i16G_methods};
struct B_OrdD_i16 B_OrdD_i16G_instance = {&B_OrdD_i16G_methods};
struct B_DivD_i16 B_DivD_i16G_instance = {&B_DivD_i16G_methods};
struct B_LogicalD_IntegralD_i16 B_LogicalD_IntegralD_i16G_instance = {&B_LogicalD_IntegralD_i16G_methods, (B_Integral)&B_IntegralD_i16G_instance};
struct B_MinusD_IntegralD_i16 B_MinusD_IntegralD_i16G_instance = {
    &B_MinusD_IntegralD_i16G_methods,
    (B_Number)&B_IntegralD_i16G_instance,
    (B_Real)&B_IntegralD_i16G_instance,
    (B_Rational)&B_IntegralD_i16G_instance,
    (B_Integral)&B_IntegralD_i16G_instance
};
struct B_IntegralD_i16 B_IntegralD_i16G_instance = {&B_IntegralD_i16G_methods, (B_Minus)&B_MinusD_IntegralD_i16G_instance, (B_Logical)&B_LogicalD_IntegralD_i16G_instance};
struct B_HashableD_i32 B_HashableD_i32G_instance = {&B_HashableD_i32G_methods};
struct B_OrdD_i32 B_OrdD_i32G_instance = {&B_OrdD_i32G_methods};
struct B_DivD_i32 B_DivD_i32G_instance = {&B_DivD_i32G_methods};
struct B_LogicalD_IntegralD_i32 B_LogicalD_IntegralD_i32G_instance = {&B_LogicalD_IntegralD_i32G_methods, (B_Integral)&B_IntegralD_i32G_instance};
struct B_MinusD_IntegralD_i32 B_MinusD_IntegralD_i32G_instance = {
    &B_MinusD_IntegralD_i32G_methods,
    (B_Number)&B_IntegralD_i32G_instance,
    (B_Real)&B_IntegralD_i32G_instance,
    (B_Rational)&B_IntegralD_i32G_instance,
    (B_Integral)&B_IntegralD_i32G_instance
};
struct B_IntegralD_i32 B_IntegralD_i32G_instance = {&B_IntegralD_i32G_methods, (B_Minus)&B_MinusD_IntegralD_i32G_instance, (B_Logical)&B_LogicalD_IntegralD_i32G_instance};
struct B_HashableD_int B_HashableD_intG_instance = {&B_HashableD_intG_methods};
struct B_ArrayElementD_int B_ArrayElementD_intG_instance = {&B_ArrayElementD_intG_methods};
struct B_OrdD_int B_OrdD_intG_instance = {&B_OrdD_intG_methods};
struct B_MutIndexedD_array B_MutIndexedD_arrayD_intG_instance = {
    &B_MutIndexedD_arrayG_methods,
    (B_Eq)&B_OrdD_intG_instance,
    (B_Show)&B_ShowD_intG_instance,
    (B_Eq)&B_OrdD_intG_instance,
    (B_Show)&B_ShowD_intG_instance,
    (B_ArrayElement)&B_ArrayElementD_intG_instance
};
struct B_MutIndexedD_array B_MutIndexedD_arrayD_floatG_instance = {
    &B_MutIndexedD_arrayG_methods,
    (B_Eq)&B_OrdD_intG_instance,
    (B_Show)&B_ShowD_intG_instance,
    (B_Eq)&B_OrdD_intG_instance,
    (B_Show)&B_ShowD_intG_instance,
    (B_ArrayElement)&B_ArrayElementD_floatG_instance
};
struct B_ContainerD_array B_ContainerD_arrayD_intG_instance = {
    &B_ContainerD_arrayG_methods,
    (B_Eq)&B_OrdD_intG_instance,
    (B_ArrayElement)&B_ArrayElementD_intG_instance,
    (B_Eq)&B_OrdD_intG_instance
};
struct B_ContainerD_array B_ContainerD_arrayD_floatG_instance = {
    &B_ContainerD_arrayG_methods,
    (B_Eq)&B_OrdD_floatG_instance,
    (B_ArrayElement)&B_ArrayElementD_floatG_instance,
    (B_Eq)&B_OrdD_floatG_instance
};
struct B_MutIndexedD_bitarray B_MutIndexedD_bitarrayG_instance = {
    &B_MutIndexedD_bitarrayG_methods,
    (B_Eq)&B_OrdD_intG_instance,
    (B_Show)&B_ShowD_intG_instance,
    (B_Eq)&B_OrdD_intG_instance,
    (B_Show)&B_ShowD_intG_instance
};
struct B_ContainerD_bitarray B_ContainerD_bitarrayG_instance = {
    &B_ContainerD_bitarrayG_methods,
    (B_Eq)&B_HashableD_boolG_instance
};
struct B_LogicalD_bitarray B_LogicalD_bitarrayG_instance = {
    &B_LogicalD_bitarrayG_methods
};
struct B_SetD_bitset B_SetD_bitsetG_instance = {
    &B_SetD_bitsetG_methods,
    (B_Eq)&B_OrdD_intG_instance,
    (B_Eq)&B_OrdD_intG_instance,
    (B_Ord)&B_OrdD_SetD_bitsetG_instance,
    (B_Logical)&B_LogicalD_SetD_bitsetG_instance,
    (B_Minus)&B_MinusD_SetD_bitsetG_instance,
    (B_Eq)&B_OrdD_intG_instance
};
struct B_OrdD_SetD_bitset B_OrdD_SetD_bitsetG_instance = {
    &B_OrdD_SetD_bitsetG_methods,
    (B_Eq)&B_OrdD_intG_instance,
    (B_ISet)&B_SetD_bitsetG_instance,
    (B_Eq)&B_OrdD_intG_instance,
    (B_Set)&B_SetD_bitsetG_instance
};
struct B_LogicalD_SetD_bitset B_LogicalD_SetD_bitsetG_instance = {
    &B_LogicalD_SetD_bitsetG_methods,
    (B_Eq)&B_OrdD_intG_instance,
    (B_ISet)&B_SetD_bitsetG_instance,
    (B_Eq)&B_OrdD_intG_instance,
    (B_Set)&B_SetD_bitsetG_instance
};
struct B_MinusD_SetD_bitset B_MinusD_SetD_bitsetG_instance = {
    &B_MinusD_SetD_bitsetG_methods,
    (B_Eq)&B_OrdD_intG_instance,
    (B_ISet)&B_SetD_bitsetG_instance,
    (B_Eq)&B_OrdD_intG_instance,
    (B_Set)&B_SetD_bitsetG_instance
};
struct B_DivD_int B_DivD_intG_instance = {&B_DivD_intG_methods};
struct B_LogicalD_IntegralD_int B_LogicalD_IntegralD_intG_instance = {&B_LogicalD_IntegralD_intG_methods, (B_Integral)&B_IntegralD_intG_instance};
struct B_MinusD_IntegralD_int B_MinusD_IntegralD_intG_instance = {
    &B_MinusD_IntegralD_intG_methods,
    (B_Number)&B_IntegralD_intG_instance,
    (B_Real)&B_IntegralD_intG_instance,
    (B_Rational)&B_IntegralD_intG_instance,
    (B_Integral)&B_IntegralD_intG_instance
};
struct B_IntegralD_int B_IntegralD_intG_instance = {&B_IntegralD_intG_methods, (B_Minus)&B_MinusD_IntegralD_intG_instance, (B_Logical)&B_LogicalD_IntegralD_intG_instance};
struct B_HashableD_bigint B_HashableD_bigintG_instance = {&B_HashableD_bigintG_methods};
struct B_OrdD_bigint B_OrdD_bigintG_instance = {&B_OrdD_bigintG_methods};
struct B_DivD_bigint B_DivD_bigintG_instance = {&B_DivD_bigintG_methods};
struct B_LogicalD_IntegralD_bigint B_LogicalD_IntegralD_bigintG_instance = {&B_LogicalD_IntegralD_bigintG_methods, (B_Integral)&B_IntegralD_bigintG_instance};
struct B_MinusD_IntegralD_bigint B_MinusD_IntegralD_bigintG_instance = {
    &B_MinusD_IntegralD_bigintG_methods,
    (B_Number)&B_IntegralD_bigintG_instance,
    (B_Real)&B_IntegralD_bigintG_instance,
    (B_Rational)&B_IntegralD_bigintG_instance,
    (B_Integral)&B_IntegralD_bigintG_instance
};
struct B_IntegralD_bigint B_IntegralD_bigintG_instance = {&B_IntegralD_bigintG_methods, (B_Minus)&B_MinusD_IntegralD_bigintG_instance, (B_Logical)&B_LogicalD_IntegralD_bigintG_instance};
struct B_HashableD_bool  B_HashableD_boolG_instance = {&B_HashableD_boolG_methods};
struct B_RandomD_EnvRandom B_RandomD_EnvRandomG_instance = {&B_RandomD_EnvRandomG_methods};


B_ShowD_int B_ShowD_intG_witness = &B_ShowD_intG_instance;
B_BoolD_int B_BoolD_intG_witness = &B_BoolD_intG_instance;
B_ShowD_i32 B_ShowD_i32G_witness = &B_ShowD_i32G_instance;
B_BoolD_i32 B_BoolD_i32G_witness = &B_BoolD_i32G_instance;
B_ShowD_i16 B_ShowD_i16G_witness = &B_ShowD_i16G_instance;
B_BoolD_i16 B_BoolD_i16G_witness = &B_BoolD_i16G_instance;
B_ShowD_i8 B_ShowD_i8G_witness = &B_ShowD_i8G_instance;
B_BoolD_i8 B_BoolD_i8G_witness = &B_BoolD_i8G_instance;
B_ShowD_u64 B_ShowD_u64G_witness = &B_ShowD_u64G_instance;
B_BoolD_u64 B_BoolD_u64G_witness = &B_BoolD_u64G_instance;
B_ShowD_u32 B_ShowD_u32G_witness = &B_ShowD_u32G_instance;
B_BoolD_u32 B_BoolD_u32G_witness = &B_BoolD_u32G_instance;
B_ShowD_u16 B_ShowD_u16G_witness = &B_ShowD_u16G_instance;
B_BoolD_u16 B_BoolD_u16G_witness = &B_BoolD_u16G_instance;
B_ShowD_u8 B_ShowD_u8G_witness = &B_ShowD_u8G_instance;
B_BoolD_u8 B_BoolD_u8G_witness = &B_BoolD_u8G_instance;
B_ShowD_u1 B_ShowD_u1G_witness = &B_ShowD_u1G_instance;
B_BoolD_u1 B_BoolD_u1G_witness = &B_BoolD_u1G_instance;
B_ShowD_bigint B_ShowD_bigintG_witness = &B_ShowD_bigintG_instance;
B_BoolD_bigint B_BoolD_bigintG_witness = &B_BoolD_bigintG_instance;
B_ShowD_float B_ShowD_floatG_witness = &B_ShowD_floatG_instance;
B_BoolD_float B_BoolD_floatG_witness = &B_BoolD_floatG_instance;
B_ShowD_bool B_ShowD_boolG_witness = &B_ShowD_boolG_instance;
B_BoolD_bool B_BoolD_boolG_witness = &B_BoolD_boolG_instance;
B_ShowD_complex B_ShowD_complexG_witness = &B_ShowD_complexG_instance;
B_BoolD_complex B_BoolD_complexG_witness = &B_BoolD_complexG_instance;
B_ShowD_cptr B_ShowD_cptrG_witness = &B_ShowD_cptrG_instance;
B_ShowD_slice B_ShowD_sliceG_witness = &B_ShowD_sliceG_instance;
B_BoolD_slice B_BoolD_sliceG_witness = &B_BoolD_sliceG_instance;
B_ShowD_range B_ShowD_rangeG_witness = &B_ShowD_rangeG_instance;
B_BoolD_range B_BoolD_rangeG_witness = &B_BoolD_rangeG_instance;
B_ShowD_hasher B_ShowD_hasherG_witness = &B_ShowD_hasherG_instance;
B_BoolD_hasher B_BoolD_hasherG_witness = &B_BoolD_hasherG_instance;
B_ShowD_bitarray B_ShowD_bitarrayG_witness = &B_ShowD_bitarrayG_instance;
B_BoolD_bitarray B_BoolD_bitarrayG_witness = &B_BoolD_bitarrayG_instance;
B_ShowD_bitset B_ShowD_bitsetG_witness = &B_ShowD_bitsetG_instance;
B_BoolD_bitset B_BoolD_bitsetG_witness = &B_BoolD_bitsetG_instance;
B_ShowD_str B_ShowD_strG_witness = &B_ShowD_strG_instance;
B_BoolD_str B_BoolD_strG_witness = &B_BoolD_strG_instance;
B_ShowD_bytes B_ShowD_bytesG_witness = &B_ShowD_bytesG_instance;
B_BoolD_bytes B_BoolD_bytesG_witness = &B_BoolD_bytesG_instance;
B_ShowD_bytearray B_ShowD_bytearrayG_witness = &B_ShowD_bytearrayG_instance;
B_BoolD_bytearray B_BoolD_bytearrayG_witness = &B_BoolD_bytearrayG_instance;
B_BoolD_list B_BoolD_listG_witness = &B_BoolD_listG_instance;
B_BoolD_ilist B_BoolD_ilistG_witness = &B_BoolD_ilistG_instance;
B_ShowD_BaseException B_ShowD_BaseExceptionG_witness = &B_ShowD_BaseExceptionG_instance;
B_ShowD_Exception B_ShowD_ExceptionG_witness = &B_ShowD_ExceptionG_instance;
B_ShowD_IndexError B_ShowD_IndexErrorG_witness = &B_ShowD_IndexErrorG_instance;
B_ShowD_KeyError B_ShowD_KeyErrorG_witness = &B_ShowD_KeyErrorG_instance;
B_ShowD_FileNotFoundError B_ShowD_FileNotFoundErrorG_witness = &B_ShowD_FileNotFoundErrorG_instance;
B_ShowD_value B_ShowD_valueG_witness = &B_ShowD_valueG_instance;
B_BoolD_value B_BoolD_valueG_witness = &B_BoolD_valueG_instance;
B_ShowD_object B_ShowD_objectG_witness = &B_ShowD_objectG_instance;
B_BoolD_object B_BoolD_objectG_witness = &B_BoolD_objectG_instance;
B_HashableD_bytes B_HashableD_bytesG_witness = &B_HashableD_bytesG_instance;
B_MutIndexedD_array B_MutIndexedD_arrayD_intG_witness = &B_MutIndexedD_arrayD_intG_instance;
B_MutIndexedD_array B_MutIndexedD_arrayD_floatG_witness = &B_MutIndexedD_arrayD_floatG_instance;
B_ContainerD_array B_ContainerD_arrayD_intG_witness = &B_ContainerD_arrayD_intG_instance;
B_ContainerD_array B_ContainerD_arrayD_floatG_witness = &B_ContainerD_arrayD_floatG_instance;
B_MutIndexedD_bitarray B_MutIndexedD_bitarrayG_witness = &B_MutIndexedD_bitarrayG_instance;
B_ContainerD_bitarray B_ContainerD_bitarrayG_witness = &B_ContainerD_bitarrayG_instance;
B_LogicalD_bitarray B_LogicalD_bitarrayG_witness = &B_LogicalD_bitarrayG_instance;
B_SetD_bitset B_SetD_bitsetG_witness = &B_SetD_bitsetG_instance;
B_TimesD_bytes B_TimesD_bytesG_witness = &B_TimesD_bytesG_instance;
B_ContainerD_bytes B_ContainerD_bytesG_witness = &B_ContainerD_bytesG_instance;
B_ISliceableD_bytes B_ISliceableD_bytesG_witness = &B_ISliceableD_bytesG_instance;
B_OrdD_bytes B_OrdD_bytesG_witness = &B_OrdD_bytesG_instance;
B_ContainerD_bytearray B_ContainerD_bytearrayG_witness = &B_ContainerD_bytearrayG_instance;
B_TimesD_SequenceD_bytearray B_TimesD_SequenceD_bytearrayG_witness = &B_TimesD_SequenceD_bytearrayG_instance;
B_CollectionD_SequenceD_bytearray B_CollectionD_SequenceD_bytearrayG_witness = &B_CollectionD_SequenceD_bytearrayG_instance;
B_SequenceD_bytearray B_SequenceD_bytearrayG_witness = &B_SequenceD_bytearrayG_instance;
B_OrdD_bytearray B_OrdD_bytearrayG_witness = &B_OrdD_bytearrayG_instance;
B_HashableD_str B_HashableD_strG_witness = &B_HashableD_strG_instance;
B_TimesD_str B_TimesD_strG_witness = &B_TimesD_strG_instance;
B_ISliceableD_str B_ISliceableD_strG_witness = &B_ISliceableD_strG_instance;
B_ContainerD_str B_ContainerD_strG_witness = &B_ContainerD_strG_instance;
B_OrdD_str B_OrdD_strG_witness = &B_OrdD_strG_instance;
//B_IterableD_range B_IterableD_rangeG_witness = &B_IterableD_rangeG_instance;
B_IterableD_Iterator B_IterableD_IteratorG_witness = &B_IterableD_IteratorG_instance;
//B_MinusD_SetD_set B_MinusD_SetD_setG_witness = &B_MinusD_SetD_setG_instance;
//B_LogicalD_SetD_set B_LogicalD_SetD_setG_witness = &B_LogicalD_SetD_setG_instance;
//B_OrdD_SetD_set B_OrdD_SetD_setG_witness = &B_OrdD_SetD_setG_instance;
//B_IndexedD_MappingD_dict B_IndexedD_MappingD_dictG_witness = &B_IndexedD_MappingD_dictG_instance;
B_TimesD_SequenceD_list B_TimesD_SequenceD_listG_witness = &B_TimesD_SequenceD_listG_instance;
B_CollectionD_SequenceD_list B_CollectionD_SequenceD_listG_witness = &B_CollectionD_SequenceD_listG_instance;
B_SequenceD_list B_SequenceD_listG_witness = &B_SequenceD_listG_instance;
B_FreezeD_list B_FreezeD_listG_witness = &B_FreezeD_listG_instance;
B_TimesD_ISequenceD_ilist B_TimesD_ISequenceD_ilistG_witness = &B_TimesD_ISequenceD_ilistG_instance;
B_CollectionD_ISequenceD_ilist B_CollectionD_ISequenceD_ilistG_witness = &B_CollectionD_ISequenceD_ilistG_instance;
B_ISequenceD_ilist B_ISequenceD_ilistG_witness = &B_ISequenceD_ilistG_instance;
B_HashableD_complex B_HashableD_complexG_witness = &B_HashableD_complexG_instance;
B_EqD_complex B_EqD_complexG_witness = &B_EqD_complexG_instance;
B_EqD_cptr B_EqD_cptrG_witness = &B_EqD_cptrG_instance;
B_DivD_complex B_DivD_complexG_witness = &B_DivD_complexG_instance;
B_MinusD_NumberD_complex B_MinusD_NumberD_complexG_witness = &B_MinusD_NumberD_complexG_instance;
B_NumberD_complex B_NumberD_complexG_witness = &B_NumberD_complexG_instance;
B_HashableD_float B_HashableD_floatG_witness = &B_HashableD_floatG_instance;
B_ArrayElementD_float B_ArrayElementD_floatG_witness = &B_ArrayElementD_floatG_instance;
B_OrdD_float B_OrdD_floatG_witness = &B_OrdD_floatG_instance;
B_DivD_float B_DivD_floatG_witness = &B_DivD_floatG_instance;
B_MinusD_RealFloatD_float B_MinusD_RealFloatD_floatG_witness = &B_MinusD_RealFloatD_floatG_instance;
B_RealFloatD_float B_RealFloatD_floatG_witness = &B_RealFloatD_floatG_instance;
B_HashableD_u1 B_HashableD_u1G_witness = &B_HashableD_u1G_instance;
B_OrdD_u1 B_OrdD_u1G_witness = &B_OrdD_u1G_instance;
B_DivD_u1 B_DivD_u1G_witness = &B_DivD_u1G_instance;
B_LogicalD_IntegralD_u1 B_LogicalD_IntegralD_u1G_witness = &B_LogicalD_IntegralD_u1G_instance;
B_MinusD_IntegralD_u1 B_MinusD_IntegralD_u1G_witness = &B_MinusD_IntegralD_u1G_instance;
B_IntegralD_u1 B_IntegralD_u1G_witness = &B_IntegralD_u1G_instance;
B_HashableD_u8 B_HashableD_u8G_witness = &B_HashableD_u8G_instance;
B_OrdD_u8 B_OrdD_u8G_witness = &B_OrdD_u8G_instance;
B_DivD_u8 B_DivD_u8G_witness = &B_DivD_u8G_instance;
B_LogicalD_IntegralD_u8 B_LogicalD_IntegralD_u8G_witness = &B_LogicalD_IntegralD_u8G_instance;
B_MinusD_IntegralD_u8 B_MinusD_IntegralD_u8G_witness = &B_MinusD_IntegralD_u8G_instance;
B_IntegralD_u8 B_IntegralD_u8G_witness = &B_IntegralD_u8G_instance;
B_HashableD_u16 B_HashableD_u16G_witness = &B_HashableD_u16G_instance;
B_OrdD_u16 B_OrdD_u16G_witness = &B_OrdD_u16G_instance;
B_DivD_u16 B_DivD_u16G_witness = &B_DivD_u16G_instance;
B_LogicalD_IntegralD_u16 B_LogicalD_IntegralD_u16G_witness = &B_LogicalD_IntegralD_u16G_instance;
B_MinusD_IntegralD_u16 B_MinusD_IntegralD_u16G_witness = &B_MinusD_IntegralD_u16G_instance;
B_IntegralD_u16 B_IntegralD_u16G_witness = &B_IntegralD_u16G_instance;
B_HashableD_u32 B_HashableD_u32G_witness = &B_HashableD_u32G_instance;
B_OrdD_u32 B_OrdD_u32G_witness = &B_OrdD_u32G_instance;
B_DivD_u32 B_DivD_u32G_witness = &B_DivD_u32G_instance;
B_LogicalD_IntegralD_u32 B_LogicalD_IntegralD_u32G_witness = &B_LogicalD_IntegralD_u32G_instance;
B_MinusD_IntegralD_u32 B_MinusD_IntegralD_u32G_witness = &B_MinusD_IntegralD_u32G_instance;
B_IntegralD_u32 B_IntegralD_u32G_witness = &B_IntegralD_u32G_instance;
B_HashableD_u64 B_HashableD_u64G_witness = &B_HashableD_u64G_instance;
B_OrdD_u64 B_OrdD_u64G_witness = &B_OrdD_u64G_instance;
B_DivD_u64 B_DivD_u64G_witness = &B_DivD_u64G_instance;
B_LogicalD_IntegralD_u64 B_LogicalD_IntegralD_u64G_witness = &B_LogicalD_IntegralD_u64G_instance;
B_MinusD_IntegralD_u64 B_MinusD_IntegralD_u64G_witness = &B_MinusD_IntegralD_u64G_instance;
B_IntegralD_u64 B_IntegralD_u64G_witness = &B_IntegralD_u64G_instance;
B_HashableD_i16 B_HashableD_i16G_witness = &B_HashableD_i16G_instance;
B_OrdD_i16 B_OrdD_i16G_witness = &B_OrdD_i16G_instance;
B_DivD_i16 B_DivD_i16G_witness = &B_DivD_i16G_instance;
B_LogicalD_IntegralD_i16 B_LogicalD_IntegralD_i16G_witness = &B_LogicalD_IntegralD_i16G_instance;
B_MinusD_IntegralD_i16 B_MinusD_IntegralD_i16G_witness = &B_MinusD_IntegralD_i16G_instance;
B_IntegralD_i16 B_IntegralD_i16G_witness = &B_IntegralD_i16G_instance;
B_HashableD_i32 B_HashableD_i32G_witness = &B_HashableD_i32G_instance;
B_OrdD_i32 B_OrdD_i32G_witness = &B_OrdD_i32G_instance;
B_DivD_i32 B_DivD_i32G_witness = &B_DivD_i32G_instance;
B_LogicalD_IntegralD_i32 B_LogicalD_IntegralD_i32G_witness = &B_LogicalD_IntegralD_i32G_instance;
B_MinusD_IntegralD_i32 B_MinusD_IntegralD_i32G_witness = &B_MinusD_IntegralD_i32G_instance;
B_IntegralD_i32 B_IntegralD_i32G_witness = &B_IntegralD_i32G_instance;
B_HashableD_i8 B_HashableD_i8G_witness = &B_HashableD_i8G_instance;
B_OrdD_i8 B_OrdD_i8G_witness = &B_OrdD_i8G_instance;
B_DivD_i8 B_DivD_i8G_witness = &B_DivD_i8G_instance;
B_LogicalD_IntegralD_i8 B_LogicalD_IntegralD_i8G_witness = &B_LogicalD_IntegralD_i8G_instance;
B_MinusD_IntegralD_i8 B_MinusD_IntegralD_i8G_witness = &B_MinusD_IntegralD_i8G_instance;
B_IntegralD_i8 B_IntegralD_i8G_witness = &B_IntegralD_i8G_instance;
B_HashableD_int B_HashableD_intG_witness = &B_HashableD_intG_instance;
B_ArrayElementD_int B_ArrayElementD_intG_witness = &B_ArrayElementD_intG_instance;
B_OrdD_int B_OrdD_intG_witness = &B_OrdD_intG_instance;
B_DivD_int B_DivD_intG_witness = &B_DivD_intG_instance;
B_LogicalD_IntegralD_int B_LogicalD_IntegralD_intG_witness = &B_LogicalD_IntegralD_intG_instance;
B_MinusD_IntegralD_int B_MinusD_IntegralD_intG_witness = &B_MinusD_IntegralD_intG_instance;
B_IntegralD_int B_IntegralD_intG_witness = &B_IntegralD_intG_instance;
B_HashableD_bigint B_HashableD_bigintG_witness = &B_HashableD_bigintG_instance;
B_OrdD_bigint B_OrdD_bigintG_witness = &B_OrdD_bigintG_instance;
B_DivD_bigint B_DivD_bigintG_witness = &B_DivD_bigintG_instance;
B_LogicalD_IntegralD_bigint B_LogicalD_IntegralD_bigintG_witness = &B_LogicalD_IntegralD_bigintG_instance;
B_MinusD_IntegralD_bigint B_MinusD_IntegralD_bigintG_witness = &B_MinusD_IntegralD_bigintG_instance;
B_IntegralD_bigint B_IntegralD_bigintG_witness = &B_IntegralD_bigintG_instance;
B_HashableD_bool B_HashableD_boolG_witness = &B_HashableD_boolG_instance;
B_RandomD_EnvRandom B_RandomD_EnvRandomG_witness = &B_RandomD_EnvRandomG_instance;

struct B_OrdD_list B_OrdD_listD_bytesG_instance = {&B_OrdD_listG_methods, (B_Ord)&B_OrdD_bytesG_instance};
B_OrdD_list B_OrdD_listD_bytesG_witness = &B_OrdD_listD_bytesG_instance;

extern struct B_IndexedD_MappingD_dict B_IndexedD_MappingD_dictD_strG_instance;
extern struct B_IIndexedD_MappingD_dict B_IIndexedD_MappingD_dictD_strG_instance;
struct B_MappingD_dict B_MappingD_dictD_strG_instance = {
    &B_MappingD_dictG_methods,
    (B_Eq)&B_HashableD_strG_instance,
    (B_Eq)&B_HashableD_strG_instance,
    (B_Show)&B_ShowD_strG_instance,
    (B_IIndexed)&B_IIndexedD_MappingD_dictD_strG_instance,
    (B_Eq)&B_HashableD_strG_instance,
    (B_Show)&B_ShowD_strG_instance,
    (B_Indexed)&B_IndexedD_MappingD_dictD_strG_instance,
    (B_Hashable)&B_HashableD_strG_instance,
    (B_Show)&B_ShowD_strG_instance
};

struct B_IndexedD_MappingD_dict B_IndexedD_MappingD_dictD_strG_instance = {
    &B_IndexedD_MappingD_dictG_methods,
    (B_Eq)&B_HashableD_strG_instance,
    (B_Show)&B_ShowD_strG_instance,
    (B_Eq)&B_HashableD_strG_instance,
    (B_Show)&B_ShowD_strG_instance,
    (B_Eq)&B_HashableD_strG_instance,
    (B_Show)&B_ShowD_strG_instance,
    (B_Eq)&B_HashableD_strG_instance,
    (B_Show)&B_ShowD_strG_instance,
    (B_Mapping)&B_MappingD_dictD_strG_instance,
    (B_Hashable)&B_HashableD_strG_instance,
    (B_Show)&B_ShowD_strG_instance
};
struct B_IIndexedD_MappingD_dict B_IIndexedD_MappingD_dictD_strG_instance = {
    &B_IIndexedD_MappingD_dictG_methods,
    (B_Eq)&B_HashableD_strG_instance,
    (B_Show)&B_ShowD_strG_instance,
    (B_Eq)&B_HashableD_strG_instance,
    (B_Show)&B_ShowD_strG_instance,
    (B_IMapping)&B_MappingD_dictD_strG_instance,
    (B_Eq)&B_HashableD_strG_instance,
    (B_Show)&B_ShowD_strG_instance,
    (B_Mapping)&B_MappingD_dictD_strG_instance,
    (B_Hashable)&B_HashableD_strG_instance,
    (B_Show)&B_ShowD_strG_instance
};

B_MappingD_dict B_MappingD_dictD_strG_witness = &B_MappingD_dictD_strG_instance;


extern struct B_IndexedD_MappingD_dict B_IndexedD_MappingD_dictD_intG_instance;
extern struct B_IIndexedD_MappingD_dict B_IIndexedD_MappingD_dictD_intG_instance;
struct B_MappingD_dict B_MappingD_dictD_intG_instance = {
    &B_MappingD_dictG_methods,
    (B_Eq)&B_HashableD_intG_instance,
    (B_Eq)&B_HashableD_intG_instance,
    (B_Show)&B_ShowD_intG_instance,
    (B_IIndexed)&B_IIndexedD_MappingD_dictD_intG_instance,
    (B_Eq)&B_HashableD_intG_instance,
    (B_Show)&B_ShowD_intG_instance,
    (B_Indexed)&B_IndexedD_MappingD_dictD_intG_instance,
    (B_Hashable)&B_HashableD_intG_instance,
    (B_Show)&B_ShowD_intG_instance
};

struct B_IndexedD_MappingD_dict B_IndexedD_MappingD_dictD_intG_instance = {
    &B_IndexedD_MappingD_dictG_methods,
    (B_Eq)&B_HashableD_intG_instance,
    (B_Show)&B_ShowD_intG_instance,
    (B_Eq)&B_HashableD_intG_instance,
    (B_Show)&B_ShowD_intG_instance,
    (B_Eq)&B_HashableD_intG_instance,
    (B_Show)&B_ShowD_intG_instance,
    (B_Eq)&B_HashableD_intG_instance,
    (B_Show)&B_ShowD_intG_instance,
    (B_Mapping)&B_MappingD_dictD_intG_instance,
    (B_Hashable)&B_HashableD_intG_instance,
    (B_Show)&B_ShowD_intG_instance
};
struct B_IIndexedD_MappingD_dict B_IIndexedD_MappingD_dictD_intG_instance = {
    &B_IIndexedD_MappingD_dictG_methods,
    (B_Eq)&B_HashableD_intG_instance,
    (B_Show)&B_ShowD_intG_instance,
    (B_Eq)&B_HashableD_intG_instance,
    (B_Show)&B_ShowD_intG_instance,
    (B_IMapping)&B_MappingD_dictD_intG_instance,
    (B_Eq)&B_HashableD_intG_instance,
    (B_Show)&B_ShowD_intG_instance,
    (B_Mapping)&B_MappingD_dictD_intG_instance,
    (B_Hashable)&B_HashableD_intG_instance,
    (B_Show)&B_ShowD_intG_instance
};

B_MappingD_dict B_MappingD_dictD_intG_witness = &B_MappingD_dictD_intG_instance;


extern struct B_IndexedD_MappingD_dict B_IndexedD_MappingD_dictD_u64G_instance;
extern struct B_IIndexedD_MappingD_dict B_IIndexedD_MappingD_dictD_u64G_instance;
struct B_MappingD_dict B_MappingD_dictD_u64G_instance = {
    &B_MappingD_dictG_methods,
    (B_Eq)&B_HashableD_u64G_instance,
    (B_Eq)&B_HashableD_u64G_instance,
    (B_Show)&B_ShowD_u64G_instance,
    (B_IIndexed)&B_IIndexedD_MappingD_dictD_u64G_instance,
    (B_Eq)&B_HashableD_u64G_instance,
    (B_Show)&B_ShowD_u64G_instance,
    (B_Indexed)&B_IndexedD_MappingD_dictD_u64G_instance,
    (B_Hashable)&B_HashableD_u64G_instance,
    (B_Show)&B_ShowD_u64G_instance
};

struct B_IndexedD_MappingD_dict B_IndexedD_MappingD_dictD_u64G_instance = {
    &B_IndexedD_MappingD_dictG_methods,
    (B_Eq)&B_HashableD_u64G_instance,
    (B_Show)&B_ShowD_u64G_instance,
    (B_Eq)&B_HashableD_u64G_instance,
    (B_Show)&B_ShowD_u64G_instance,
    (B_Eq)&B_HashableD_u64G_instance,
    (B_Show)&B_ShowD_u64G_instance,
    (B_Eq)&B_HashableD_u64G_instance,
    (B_Show)&B_ShowD_u64G_instance,
    (B_Mapping)&B_MappingD_dictD_u64G_instance,
    (B_Hashable)&B_HashableD_u64G_instance,
    (B_Show)&B_ShowD_u64G_instance
};
struct B_IIndexedD_MappingD_dict B_IIndexedD_MappingD_dictD_u64G_instance = {
    &B_IIndexedD_MappingD_dictG_methods,
    (B_Eq)&B_HashableD_u64G_instance,
    (B_Show)&B_ShowD_u64G_instance,
    (B_Eq)&B_HashableD_u64G_instance,
    (B_Show)&B_ShowD_u64G_instance,
    (B_IMapping)&B_MappingD_dictD_u64G_instance,
    (B_Eq)&B_HashableD_u64G_instance,
    (B_Show)&B_ShowD_u64G_instance,
    (B_Mapping)&B_MappingD_dictD_u64G_instance,
    (B_Hashable)&B_HashableD_u64G_instance,
    (B_Show)&B_ShowD_u64G_instance
};

B_MappingD_dict B_MappingD_dictD_u64G_witness = &B_MappingD_dictD_u64G_instance;


extern struct B_IndexedD_MappingD_dict B_IndexedD_MappingD_dictD_bytesG_instance;
extern struct B_IIndexedD_MappingD_dict B_IIndexedD_MappingD_dictD_bytesG_instance;
struct B_MappingD_dict B_MappingD_dictD_bytesG_instance = {
    &B_MappingD_dictG_methods,
    (B_Eq)&B_HashableD_bytesG_instance,
    (B_Eq)&B_HashableD_bytesG_instance,
    (B_Show)&B_ShowD_bytesG_instance,
    (B_IIndexed)&B_IIndexedD_MappingD_dictD_bytesG_instance,
    (B_Eq)&B_HashableD_bytesG_instance,
    (B_Show)&B_ShowD_bytesG_instance,
    (B_Indexed)&B_IndexedD_MappingD_dictD_bytesG_instance,
    (B_Hashable)&B_HashableD_bytesG_instance,
    (B_Show)&B_ShowD_bytesG_instance
};

struct B_IndexedD_MappingD_dict B_IndexedD_MappingD_dictD_bytesG_instance = {
    &B_IndexedD_MappingD_dictG_methods,
    (B_Eq)&B_HashableD_bytesG_instance,
    (B_Show)&B_ShowD_bytesG_instance,
    (B_Eq)&B_HashableD_bytesG_instance,
    (B_Show)&B_ShowD_bytesG_instance,
    (B_Eq)&B_HashableD_bytesG_instance,
    (B_Show)&B_ShowD_bytesG_instance,
    (B_Eq)&B_HashableD_bytesG_instance,
    (B_Show)&B_ShowD_bytesG_instance,
    (B_Mapping)&B_MappingD_dictD_bytesG_instance,
    (B_Hashable)&B_HashableD_bytesG_instance,
    (B_Show)&B_ShowD_bytesG_instance
};
struct B_IIndexedD_MappingD_dict B_IIndexedD_MappingD_dictD_bytesG_instance = {
    &B_IIndexedD_MappingD_dictG_methods,
    (B_Eq)&B_HashableD_bytesG_instance,
    (B_Show)&B_ShowD_bytesG_instance,
    (B_Eq)&B_HashableD_bytesG_instance,
    (B_Show)&B_ShowD_bytesG_instance,
    (B_IMapping)&B_MappingD_dictD_bytesG_instance,
    (B_Eq)&B_HashableD_bytesG_instance,
    (B_Show)&B_ShowD_bytesG_instance,
    (B_Mapping)&B_MappingD_dictD_bytesG_instance,
    (B_Hashable)&B_HashableD_bytesG_instance,
    (B_Show)&B_ShowD_bytesG_instance
};

B_MappingD_dict B_MappingD_dictD_bytesG_witness = &B_MappingD_dictD_bytesG_instance;

///

extern struct B_OrdD_SetD_set B_OrdD_SetD_setD_strG_instance;
extern struct B_LogicalD_SetD_set B_LogicalD_SetD_setD_strG_instance;
extern struct B_MinusD_SetD_set B_MinusD_SetD_setD_strG_instance;

struct B_SetD_set B_SetD_setD_strG_instance = {&B_SetD_setG_methods, (B_Eq)&B_HashableD_strG_instance, (B_Eq)&B_HashableD_strG_instance,
                                               (B_Ord)&B_OrdD_SetD_setD_strG_instance, (B_Logical)&B_LogicalD_SetD_setD_strG_instance,
                                               (B_Minus)& B_MinusD_SetD_setD_strG_instance, (B_Eq)&B_HashableD_strG_instance,
                                               (B_Hashable)&B_HashableD_strG_instance};

struct B_OrdD_SetD_set B_OrdD_SetD_setD_strG_instance = {&B_OrdD_SetD_setG_methods, (B_Eq)&B_HashableD_strG_instance,
                                                         (B_ISet)&B_SetD_setD_strG_instance, (B_Eq)&B_HashableD_strG_instance,
                                                         (B_Set)&B_SetD_setD_strG_instance, (B_Hashable)&B_HashableD_strG_instance};
struct B_LogicalD_SetD_set B_LogicalD_SetD_setD_strG_instance = {&B_LogicalD_SetD_setG_methods, (B_Eq)&B_HashableD_strG_instance,
                                                            (B_ISet)&B_SetD_setD_strG_instance, (B_Eq)&B_HashableD_strG_instance,
                                                            (B_Set)&B_SetD_setD_strG_instance, (B_Hashable)&B_HashableD_strG_instance};
struct B_MinusD_SetD_set B_MinusD_SetD_setD_strG_instance = {&B_MinusD_SetD_setG_methods, (B_Eq)&B_HashableD_strG_instance,
                                                         (B_ISet)&B_SetD_setD_strG_instance, (B_Eq)&B_HashableD_strG_instance,
                                                         (B_Set)&B_SetD_setD_strG_instance, (B_Hashable)&B_HashableD_strG_instance};

B_SetD_set B_SetD_SetD_strG_witness = &B_SetD_setD_strG_instance;

///

extern struct B_OrdD_SetD_set B_OrdD_SetD_setD_intG_instance;
extern struct B_LogicalD_SetD_set B_LogicalD_SetD_setD_intG_instance;
extern struct B_MinusD_SetD_set B_MinusD_SetD_setD_intG_instance;

struct B_SetD_set B_SetD_setD_intG_instance = {&B_SetD_setG_methods, (B_Eq)&B_HashableD_intG_instance, (B_Eq)&B_HashableD_intG_instance,
                                               (B_Ord)&B_OrdD_SetD_setD_intG_instance, (B_Logical)&B_LogicalD_SetD_setD_intG_instance,
                                               (B_Minus)& B_MinusD_SetD_setD_intG_instance, (B_Eq)&B_HashableD_intG_instance,
                                               (B_Hashable)&B_HashableD_intG_instance};


struct B_OrdD_SetD_set B_OrdD_SetD_setD_intG_instance = {&B_OrdD_SetD_setG_methods, (B_Eq)&B_HashableD_intG_instance,
                                                         (B_ISet)&B_SetD_setD_intG_instance, (B_Eq)&B_HashableD_intG_instance,
                                                         (B_Set)&B_SetD_setD_intG_instance, (B_Hashable)&B_HashableD_intG_instance};
struct B_LogicalD_SetD_set B_LogicalD_SetD_setD_intG_instance = {&B_LogicalD_SetD_setG_methods, (B_Eq)&B_HashableD_intG_instance,
                                                            (B_ISet)&B_SetD_setD_intG_instance, (B_Eq)&B_HashableD_intG_instance,
                                                            (B_Set)&B_SetD_setD_intG_instance, (B_Hashable)&B_HashableD_intG_instance};
struct B_MinusD_SetD_set B_MinusD_SetD_setD_intG_instance = {&B_MinusD_SetD_setG_methods, (B_Eq)&B_HashableD_intG_instance,
                                                         (B_ISet)&B_SetD_setD_intG_instance, (B_Eq)&B_HashableD_intG_instance,
                                                         (B_Set)&B_SetD_setD_intG_instance, (B_Hashable)&B_HashableD_intG_instance};

B_SetD_set B_SetD_SetD_intG_witness = &B_SetD_setD_intG_instance;

///

extern struct B_OrdD_SetD_set B_OrdD_SetD_setD_u64G_instance;
extern struct B_LogicalD_SetD_set B_LogicalD_SetD_setD_u64G_instance;
extern struct B_MinusD_SetD_set B_MinusD_SetD_setD_u64G_instance;

struct B_SetD_set B_SetD_setD_u64G_instance = {&B_SetD_setG_methods, (B_Eq)&B_HashableD_u64G_instance, (B_Eq)&B_HashableD_u64G_instance,
                                               (B_Ord)&B_OrdD_SetD_setD_u64G_instance, (B_Logical)&B_LogicalD_SetD_setD_u64G_instance,
                                               (B_Minus)& B_MinusD_SetD_setD_u64G_instance, (B_Eq)&B_HashableD_u64G_instance,
                                               (B_Hashable)&B_HashableD_u64G_instance};


struct B_OrdD_SetD_set B_OrdD_SetD_setD_u64G_instance = {&B_OrdD_SetD_setG_methods, (B_Eq)&B_HashableD_u64G_instance,
                                                         (B_ISet)&B_SetD_setD_u64G_instance, (B_Eq)&B_HashableD_u64G_instance,
                                                         (B_Set)&B_SetD_setD_u64G_instance, (B_Hashable)&B_HashableD_u64G_instance};
struct B_LogicalD_SetD_set B_LogicalD_SetD_setD_u64G_instance = {&B_LogicalD_SetD_setG_methods, (B_Eq)&B_HashableD_u64G_instance,
                                                            (B_ISet)&B_SetD_setD_u64G_instance, (B_Eq)&B_HashableD_u64G_instance,
                                                            (B_Set)&B_SetD_setD_u64G_instance, (B_Hashable)&B_HashableD_u64G_instance};
struct B_MinusD_SetD_set B_MinusD_SetD_setD_u64G_instance = {&B_MinusD_SetD_setG_methods, (B_Eq)&B_HashableD_u64G_instance,
                                                         (B_ISet)&B_SetD_setD_u64G_instance, (B_Eq)&B_HashableD_u64G_instance,
                                                         (B_Set)&B_SetD_setD_u64G_instance, (B_Hashable)&B_HashableD_u64G_instance};

B_SetD_set B_SetD_SetD_u64G_witness = &B_SetD_setD_u64G_instance;

///

extern struct B_OrdD_SetD_set B_OrdD_SetD_setD_bytesG_instance;
extern struct B_LogicalD_SetD_set B_LogicalD_SetD_setD_bytesG_instance;
extern struct B_MinusD_SetD_set B_MinusD_SetD_setD_bytesG_instance;

struct B_SetD_set B_SetD_setD_bytesG_instance = {&B_SetD_setG_methods, (B_Eq)&B_HashableD_bytesG_instance, (B_Eq)&B_HashableD_bytesG_instance,
                                               (B_Ord)&B_OrdD_SetD_setD_bytesG_instance, (B_Logical)&B_LogicalD_SetD_setD_bytesG_instance,
                                               (B_Minus)& B_MinusD_SetD_setD_bytesG_instance, (B_Eq)&B_HashableD_bytesG_instance,
                                               (B_Hashable)&B_HashableD_bytesG_instance};


struct B_OrdD_SetD_set B_OrdD_SetD_setD_bytesG_instance = {&B_OrdD_SetD_setG_methods, (B_Eq)&B_HashableD_bytesG_instance,
                                                         (B_ISet)&B_SetD_setD_bytesG_instance, (B_Eq)&B_HashableD_bytesG_instance,
                                                         (B_Set)&B_SetD_setD_bytesG_instance, (B_Hashable)&B_HashableD_bytesG_instance};
struct B_LogicalD_SetD_set B_LogicalD_SetD_setD_bytesG_instance = {&B_LogicalD_SetD_setG_methods, (B_Eq)&B_HashableD_bytesG_instance,
                                                            (B_ISet)&B_SetD_setD_bytesG_instance, (B_Eq)&B_HashableD_bytesG_instance,
                                                            (B_Set)&B_SetD_setD_bytesG_instance, (B_Hashable)&B_HashableD_bytesG_instance};
struct B_MinusD_SetD_set B_MinusD_SetD_setD_bytesG_instance = {&B_MinusD_SetD_setG_methods, (B_Eq)&B_HashableD_bytesG_instance,
                                                         (B_ISet)&B_SetD_setD_bytesG_instance, (B_Eq)&B_HashableD_bytesG_instance,
                                                         (B_Set)&B_SetD_setD_bytesG_instance, (B_Hashable)&B_HashableD_bytesG_instance};

B_SetD_set B_SetD_SetD_bytesG_witness = &B_SetD_setD_bytesG_instance;

#pragma clang diagnostic pop

struct B_TimesD_vec8 B_TimesD_vec8G_instance = {&B_TimesD_vec8G_methods};
struct B_MinusD_vec8 B_MinusD_vec8G_instance = {&B_MinusD_vec8G_methods};
B_TimesD_vec8 B_TimesD_vec8G_witness = &B_TimesD_vec8G_instance;
B_MinusD_vec8 B_MinusD_vec8G_witness = &B_MinusD_vec8G_instance;
