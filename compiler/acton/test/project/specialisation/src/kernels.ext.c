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

// With only Plus to dispatch on, this witness must still run the generic
// loop. For [3, 5] the result is 37 - 3 - 5.
static $WORD alternate_add(B_Plus self, $WORD x, $WORD y) {
    return toB_int(fromB_int((B_int)x) - fromB_int((B_int)y));
}

int64_t numericQ_kernelsQ_alternate_list(B_list xs) {
    struct B_PlusG_class methods = { .__zero__ = alternate_zero, .__add__ = alternate_add };
    struct B_Plus plus = { .$class = &methods };
    return fromB_int((B_int)numericQ_kernelsQ_list_sum(&plus, xs));
}
