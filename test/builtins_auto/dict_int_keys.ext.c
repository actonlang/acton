#include <gc.h>
#include <string.h>

void dict_int_keysQ___ext_init__(void) {}

// Use the builtin methods through a different witness object. The dict must
// continue to honour its own witness even for a call taking a raw int key.
B_dict dict_int_keysQ_other_witness(void) {
    static struct B_HashableD_int witness;
    witness = *B_HashableD_intG_witness;
    return B_dictG_new((B_Hashable)&witness, NULL, NULL);
}

bool dict_int_keysQ_compact(B_dict d) {
    struct $TableG_class *cls = *(struct $TableG_class **)d->table;
    return strcmp(cls->$name, "dict i64 table") == 0;
}

B_dict dict_int_keysQ_restore(B_dict d) {
    return (B_dict)B_deserialize(B_serialize((B_value)d));
}

B_Iterator dict_int_keysQ_resume(B_Iterator it) {
    return (B_Iterator)B_deserialize(B_serialize((B_value)it));
}

B_NoneType dict_int_keysQ_collect(void) {
    GC_gcollect();
    return B_None;
}
