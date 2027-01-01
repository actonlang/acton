// Included after int.h and float.h. A numeric read can select the storage
// at runtime, or a versioned loop can pass its decision to every read.
enum { B_LIST_DYNAMIC = -1, B_LIST_BOXED_READ, B_LIST_RAW_READ };

static inline $WORD B_list_at(B_list a, int64_t i) {
    switch (B_list_kind(a)) {
        case B_LIST_INT: return toB_int(((int64_t *)a->data)[i]);
        case B_LIST_FLOAT: return toB_float(((double *)a->data)[i]);
        default: return a->data[i];
    }
}

static inline int64_t B_list_value_int(B_list_base a, int64_t i, int mode) {
    if (mode == B_LIST_RAW_READ || (mode == B_LIST_DYNAMIC && B_list_kind(a) == B_LIST_INT))
        return ((int64_t *)a->data)[i];
    return ((B_int)a->data[i])->val;
}
static inline int64_t B_list_read_int(B_list_base a, int64_t n, int mode) {
    const int64_t i = n < 0 ? a->length + n : n;
    if (i < 0 || i >= a->length)
        B_IndexError_raise(i, (B_str)&list_getitem_msg);
    return B_list_value_int(a, i, mode);
}
static inline bool B_list_next_int(B_IteratorD_list it, int64_t *out, int mode) {
    B_list a = it->data;
    if (it->nxt >= a->length) return false;
    *out = B_list_value_int(a, it->nxt++, mode);
    return true;
}

static inline double B_list_value_float(B_list_base a, int64_t i, int mode) {
    if (mode == B_LIST_RAW_READ || (mode == B_LIST_DYNAMIC && B_list_kind(a) == B_LIST_FLOAT))
        return ((double *)a->data)[i];
    return ((B_float)a->data[i])->val;
}
static inline double B_list_read_float(B_list_base a, int64_t n, int mode) {
    const int64_t i = n < 0 ? a->length + n : n;
    if (i < 0 || i >= a->length)
        B_IndexError_raise(i, (B_str)&list_getitem_msg);
    return B_list_value_float(a, i, mode);
}
static inline bool B_list_next_float(B_IteratorD_list it, double *out, int mode) {
    B_list a = it->data;
    if (it->nxt >= a->length) return false;
    *out = B_list_value_float(a, it->nxt++, mode);
    return true;
}
