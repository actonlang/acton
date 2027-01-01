// The variadic functions of base. Zig cannot define a C variadic function on
// every target that Acton builds for, so they stay in C.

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

// The str that vsnprintf makes of its arguments
B_str $FORMAT(const char *format, ...) {
    va_list args, sizing;
    va_start(args, format);
    va_copy(sizing, args);
    int size = vsnprintf(NULL, 0, format, sizing);
    va_end(sizing);
    // vsnprintf writes a NUL after the text, for which the value gets one
    // byte more than it keeps
    B_str res = actStrUnfilled(0, size < 0 ? 0 : (int64_t)size + 1);
    if (size >= 0)
        vsnprintf((char *)res->bytes, (size_t)size + 1, format, args);
    va_end(args);
    return str_printed(res, size);
}

int format_args_int(struct format_args *args) {
    return va_arg(args->list, int);
}

int64_t format_args_int64(struct format_args *args) {
    return va_arg(args->list, int64_t);
}

double format_args_double(struct format_args *args) {
    return va_arg(args->list, double);
}

B_str format_args_str(struct format_args *args) {
    return va_arg(args->list, B_str);
}

B_str $FORMAT_len(const char *format, int64_t nbytes, ...) {
    struct format_args args, sizing;
    va_start(args.list, nbytes);
    va_copy(sizing.list, args.list);
    B_str res = str_format(format, nbytes, &sizing, &args);
    va_end(sizing.list);
    va_end(args.list);
    return res;
}
