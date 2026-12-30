void numericQ_divisionQ___ext_init__(void) {}

// An integer array alone must not select the builtin division worker.
static $WORD fixed_quotient(B_Div self, $WORD x, $WORD y) {
    return toB_float(13.5);
}

double numericQ_divisionQ_alternate_div(B_array a) {
    struct B_DivG_class methods = { .__truediv__ = fixed_quotient };
    struct B_Div div = { .$class = &methods };
    return numericQ_divisionQ_sum_ratios(
        (B_ArrayElement)B_ArrayElementD_intG_witness, &div, a, a, 2);
}
