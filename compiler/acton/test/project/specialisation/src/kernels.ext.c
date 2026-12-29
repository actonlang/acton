void numericQ_kernelsQ___ext_init__(void) {}

// Call the ordinary generic entry with the builtin integer array and equality
// witnesses, but a different Plus. Only the fallback honours its zero.
static $WORD alternate_zero(B_Plus self) {
    return toB_int(37);
}

int64_t numericQ_kernelsQ_alternate(B_array empty) {
    struct B_PlusG_class methods = { .__zero__ = alternate_zero };
    struct B_Plus plus = { .$class = &methods };
    return fromB_int((B_int)numericQ_kernelsQ_total(
        (B_ArrayElement)B_ArrayElementD_intG_witness, &plus,
        (B_Eq)B_OrdD_intG_witness, empty));
}
