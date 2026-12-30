void numericQ_stepsQ___ext_init__(void) {}

// Supply the usual array and addition witnesses but a different scalar step.
static $WORD fixed_step(numericQ_stepsQ_Step self, $WORD x, $WORD y, $WORD acc) {
    return toB_float(37.0);
}

double numericQ_stepsQ_alternate(B_array a) {
    struct numericQ_stepsQ_StepG_class methods = { .advance = fixed_step };
    struct numericQ_stepsQ_Step step = { .$class = &methods };
    B_float result = (B_float)numericQ_stepsQ_fold(
        (B_ArrayElement)B_ArrayElementD_floatG_witness,
        (B_Plus)B_RealFloatD_floatG_witness, &step, a, a, 1);
    return result->val;
}
