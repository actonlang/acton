// The variadic functions of base, which generated C calls. Zig cannot define
// a C variadic function on every target that Acton builds for, so they stay
// in C.

// The __init__ of tuple, which $NEWTUPLE calls: the components follow size
B_NoneType B_tupleD___init__(B_tuple self, int size, ...) {
    va_list args;
    va_start(args, size);
    self->size = size;
    for (int i = 0; i < size; i++)
        self->components[i] = va_arg(args, $WORD);
    va_end(args);
    return B_None;
}

B_list B_mk_list(int len, ...) {
    B_list res = B_listD_new(len);
    res->length = len;
    // The array is reached through res, not held in a local since its
    // allocation
    $WORD *data = res->data;
    ACTON_WBAR_RANGE(data, data, len * sizeof($WORD));
    va_list args;
    va_start(args, len);
    for (int i = 0; i < len; i++)
        data[i] = va_arg(args, $WORD);
    return res;
}

B_set B_mk_set(int len, B_Hashable w,...) {
    B_set res = B_set_sized(w, len);
    va_list args;
    va_start(args, w);
    for (int i=0; i < len; i++) {
        B_set_add(res, va_arg(args, $WORD));
    }
    return res;
}

B_dict B_mk_dict(int len, B_Hashable w,...) {
    B_dict res = B_dictG_new(w, NULL, NULL);
    va_list args;
    va_start(args, w);
    for (int i=0; i < len; i++) {
        B_tuple t =  va_arg(args, B_tuple);
        B_dictD_setitem(res, t->components[0], t->components[1]);
    }
    return res;
}
