#define stdQ_fixedarrayQ_FixedArrayG_CUSTOM_SERIALIZATION

struct stdQ_fixedarrayQ_FixedArray {
    struct stdQ_fixedarrayQ_FixedArrayG_class *$class;
    B_ArrayElement W_ArrayElementD_A;
    B_array storage;
};
#define stdQ_fixedarrayQ_FixedArrayG_GCFIELDS(F, X) \
    F(struct stdQ_fixedarrayQ_FixedArray, W_ArrayElementD_A, X) \
    F(struct stdQ_fixedarrayQ_FixedArray, storage, X)

void stdQ_fixedarrayQ___ext_init__(void) {
}

static bool fixedarray_has_layout(stdQ_fixedarrayQ_FixedArray self) {
    return self && self->$class == &stdQ_fixedarrayQ_FixedArrayG_methods;
}

static void fixedarray_check_layout(stdQ_fixedarrayQ_FixedArray self) {
    if (!fixedarray_has_layout(self))
        RAISE(B_ValueError, actStrFromCString("FixedArray has an opaque storage layout"));
}

static B_array fixedarray_storage(stdQ_fixedarrayQ_FixedArray self) {
    fixedarray_check_layout(self);
    if (!self->storage)
        RAISE(B_ValueError, actStrFromCString("FixedArray is not initialized"));
    return self->storage;
}

B_NoneType stdQ_fixedarrayQ_FixedArrayD___init__(
    stdQ_fixedarrayQ_FixedArray self, B_ArrayElement elements, int64_t length,
    $WORD initial, B_Iterator values) {
    fixedarray_check_layout(self);
    if (self->storage)
        RAISE(B_ValueError, actStrFromCString("FixedArray is already initialized"));
    if ((void *)values == B_None)
        values = NULL;
    if (values && initial != B_None)
        RAISE(B_ValueError, actStrFromCString("Specify either an initial value or an iterator"));

    B_array storage = B_arrayG_new(elements, length, initial);
    if (values) {
        $WORD element;
        for (int64_t index = 0; index < length; index++) {
            if (!values->$class->__next__(values, &element))
                RAISE(B_ValueError, actStrFromCString("FixedArray length mismatch"));
            B_arrayD___setitem__(storage, index, element);
        }
        if (values->$class->__next__(values, &element))
            RAISE(B_ValueError, actStrFromCString("FixedArray length mismatch"));
    }
    ACTON_STORE_ATTR(self, W_ArrayElementD_A, elements);
    ACTON_STORE_ATTR(self, storage, storage);
    return B_None;
}

$WORD stdQ_fixedarrayQ_FixedArrayD__at(stdQ_fixedarrayQ_FixedArray self, int64_t index) {
    return B_arrayD___getitem__(fixedarray_storage(self), index);
}

double $fixedarrayD_U__getitem_float(stdQ_fixedarrayQ_FixedArray self, int64_t index) {
    return $arrayD_U__getitem_float(fixedarray_storage(self), index);
}

B_array $fixedarrayD_U_try_storage(stdQ_fixedarrayQ_FixedArray self) {
    return fixedarray_has_layout(self) ? self->storage : NULL;
}

stdQ_fixedarrayQ_FixedArray toB_FixedArray8Float(acton_vec8 value) {
    stdQ_fixedarrayQ_FixedArray box = stdQ_fixedarrayQ_FixedArrayG_new(
        (B_ArrayElement)B_ArrayElementD_floatG_witness, 8, B_None, (B_Iterator)B_None);
    memcpy(box->storage->data, &value, sizeof value);
    return box;
}

acton_vec8 fromB_FixedArray8Float(stdQ_fixedarrayQ_FixedArray value) {
    B_array storage = $fixedarrayD_U_try_storage(value);
    if (!storage || storage->kind != B_ARRAY_FLOAT || storage->length != 8)
        RAISE(B_ValueError, actStrFromCString("Expected eight floats in FixedArray"));
    acton_vec8 raw;
    memcpy(&raw, storage->data, sizeof raw);
    return raw;
}

_Noreturn void $fixedarray8_index_error(int64_t index) {
    RAISE(B_IndexError, index, actStrFromCString("array index out of range"));
}

int64_t stdQ_fixedarrayQ_FixedArrayD__length(stdQ_fixedarrayQ_FixedArray self) {
    return $arrayD_U__len(fixedarray_storage(self));
}

B_Iterator stdQ_fixedarrayQ_FixedArrayD__iterator(stdQ_fixedarrayQ_FixedArray self) {
    return (B_Iterator)B_IteratorD_arrayG_new(fixedarray_storage(self));
}

void stdQ_fixedarrayQ_FixedArrayD___serialize__(stdQ_fixedarrayQ_FixedArray self, $Serial$state state) {
    $step_serialize(self->W_ArrayElementD_A, state);
    $step_serialize(fixedarray_storage(self), state);
}

stdQ_fixedarrayQ_FixedArray stdQ_fixedarrayQ_FixedArrayD___deserialize__(
    stdQ_fixedarrayQ_FixedArray self, $Serial$state state) {
    if (!self) {
        self = acton_new(sizeof *self, &stdQ_fixedarrayQ_FixedArrayG_methods, stdQ_fixedarrayQ_FixedArrayG_GCKIND);
        if (!state)
            return self;
        $DREGISTER(self, state);
    }
    ACTON_STORE_ATTR(self, W_ArrayElementD_A, $step_deserialize(state));
    ACTON_STORE_ATTR(self, storage, $step_deserialize(state));
    return self;
}

stdQ_fixedarrayQ_FixedArray stdQ_fixedarrayQ_CollectionD_FixedArrayD___fromiter__(
    stdQ_fixedarrayQ_CollectionD_FixedArray witness, B_Iterable iterable, $WORD values) {
    return stdQ_fixedarrayQ_FixedArrayG_new(
        witness->W_ArrayElementD_AD_CollectionD_FixedArray, witness->W_length_ND_stored,
        B_None, iterable->$class->__iter__(iterable, values));
}
