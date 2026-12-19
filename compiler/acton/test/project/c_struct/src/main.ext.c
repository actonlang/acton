#include <gc/gc_mark.h>

void c_structQ_mainQ___ext_init__(void) {}

// The instance structs of the classes whose __init__ is NotImplemented, each
// with its field list, which names every member after $class (rts/common.h).
// The .c of the module checks each list after this file.
struct c_structQ_mainQ_Handle {
    struct c_structQ_mainQ_HandleG_class *$class;
    int64_t n;
    B_str name;
};
#define c_structQ_mainQ_HandleG_GCFIELDS(F, X) \
    F(struct c_structQ_mainQ_Handle, name, X) \
    F(struct c_structQ_mainQ_Handle, n, X)

struct c_structQ_mainQ_Counted {
    struct c_structQ_mainQ_CountedG_class *$class;
    int64_t count;
};
#define c_structQ_mainQ_CountedG_GCFIELDS(F, X) \
    F(struct c_structQ_mainQ_Counted, count, X)

B_NoneType c_structQ_mainQ_HandleD___init__(c_structQ_mainQ_Handle self, int64_t n, B_str name) {
    self->n = n;
    ACTON_STORE(self, self->name, name);
    return B_None;
}

int64_t c_structQ_mainQ_HandleD_get(c_structQ_mainQ_Handle self) {
    return self->n;
}

B_str c_structQ_mainQ_HandleD_name(c_structQ_mainQ_Handle self) {
    return self->name;
}

B_NoneType c_structQ_mainQ_CountedD___init__(c_structQ_mainQ_Counted self) {
    self->count = 0;
    return B_None;
}

static void append(B_list words, int64_t w) {
    B_SequenceD_list wit = B_SequenceD_listG_witness;
    wit->$class->append(wit, words, toB_int(w));
}

// The bits of a bitmap descriptor from the most significant one on, which is
// that of word 0
B_list c_structQ_mainQ_named_words($WORD o) {
    GC_word d = ((B_value)o)->$class->$GCdescr;
    B_list words = B_listD_new(0);
    if ((d & GC_DS_TAGS) != GC_DS_BITMAP) {
        append(words, -1);
        return words;
    }
    for (int w = 0; w < 62; w++)
        if ((d >> (63 - w)) & 1)
            append(words, w);
    return words;
}
