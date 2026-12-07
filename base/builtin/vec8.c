static struct B_ValueError B_vec8_invalid_serialization_error =
    STATIC_EXCEPTION(B_ValueError, "invalid serialized vec8");

B_vec8 toB_vec8(acton_vec8 value) {
    B_vec8 box = acton_malloc(sizeof(struct B_vec8));
    box->$class = &B_vec8G_methods;
    box->val = value;
    return box;
}

acton_vec8 B_vec8G_new(double a0, double a1, double a2, double a3,
                       double a4, double a5, double a6, double a7) {
    return B_vec8_make(a0, a1, a2, a3, a4, a5, a6, a7);
}

B_NoneType B_vec8D___init__(B_vec8 self, double a0, double a1, double a2, double a3,
                           double a4, double a5, double a6, double a7) {
    self->val = B_vec8_make(a0, a1, a2, a3, a4, a5, a6, a7);
    return B_None;
}

bool B_vec8D_any_le(B_vec8 self, double bound) {
    return B_vec8_any_le(self->val, bound);
}

int64_t B_vec8D_mask_le(B_vec8 self, double bound) {
    return B_vec8_mask_le(self->val, bound);
}

B_vec8 B_TimesD_vec8D___zero__(B_TimesD_vec8 witness) {
    return toB_vec8((acton_vec8){0});
}

B_vec8 B_TimesD_vec8D___add__(B_TimesD_vec8 witness, B_vec8 a, B_vec8 b) {
    return toB_vec8(B_vec8_add(a->val, b->val));
}

B_vec8 B_TimesD_vec8D___mul__(B_TimesD_vec8 witness, B_vec8 a, B_vec8 b) {
    return toB_vec8(B_vec8_mul(a->val, b->val));
}

B_vec8 B_MinusD_vec8D___sub__(B_MinusD_vec8 witness, B_vec8 a, B_vec8 b) {
    return toB_vec8(B_vec8_sub(a->val, b->val));
}

void B_vec8_serialize_raw(acton_vec8 value, $Serial$state state) {
    $ROW row = $add_header(VEC8_ID, sizeof(value) / sizeof($WORD), state);
    memcpy(row->blob, &value, sizeof(value));
}

acton_vec8 B_vec8_deserialize_raw($Serial$state state) {
    acton_vec8 value;
    $ROW row = state->row;
    if (!row || row->class_id != VEC8_ID || row->blob_size != sizeof(value) / sizeof($WORD))
        RAISE_EXC(&B_vec8_invalid_serialization_error);
    memcpy(&value, row->blob, sizeof(value));
    state->row = row->next;
    state->row_no++;
    return value;
}

void B_vec8D___serialize__(B_vec8 self, $Serial$state state) {
    B_vec8_serialize_raw(self->val, state);
}

B_vec8 B_vec8D___deserialize__(B_vec8 self, $Serial$state state) {
    if (!self)
        self = toB_vec8((acton_vec8){0});
    if (state)
        self->val = B_vec8_deserialize_raw(state);
    return self;
}
