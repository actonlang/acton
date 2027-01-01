#include <gc.h>
#include <gc/gc_mark.h>

void list_numericQ___ext_init__(void) {}

int64_t list_numericQ_storage(B_list xs) {
    int kind = B_list_kind(xs);
    if (xs->data && GC_base(xs->data) &&
        GC_get_kind_and_size(xs->data, NULL) != (kind == B_LIST_BOXED ? GC_I_NORMAL : GC_I_PTRFREE))
        return -1;
    return kind;
}

int64_t list_numericQ_capacity(B_list xs) {
    return B_list_capacity(xs);
}

B_list list_numericQ_round_trip(B_list xs) {
    return (B_list)B_deserialize(B_serialize((B_value)xs));
}

int64_t list_numericQ_bits(double x) {
    int64_t n;
    memcpy(&n, &x, sizeof(n));
    return n;
}

B_NoneType list_numericQ_collect(void) {
    GC_gcollect();
    return B_None;
}
