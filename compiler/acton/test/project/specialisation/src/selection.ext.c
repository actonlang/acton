void numericQ_selectionQ___ext_init__(void) {}

// Replace just one witness at each call. Every entry must still execute
// the generic body with the supplied implementation.
static bool always_equal(B_Eq self, $WORD x, $WORD y) { return true; }
static bool never_less(B_Ord self, $WORD x, $WORD y) { return false; }
static $WORD keep_left(B_Minus self, $WORD x, $WORD y) { return x; }

bool numericQ_selectionQ_alternate_witnesses(B_array a) {
    struct B_EqG_class eq_methods = { .__eq__ = always_equal };
    struct B_Eq eq = { .$class = &eq_methods };
    struct B_OrdG_class ord_methods = { .__lt__ = never_less };
    struct B_Ord ord = { .$class = &ord_methods };
    struct B_MinusG_class minus_methods = { .__sub__ = keep_left };
    struct B_Minus minus = { .$class = &minus_methods };
    B_ArrayElement el = (B_ArrayElement)B_ArrayElementD_intG_witness;
    B_int x = toB_int(100);
    if (!numericQ_selectionQ_contains(el, &eq, a, x)) return false;
    if (numericQ_selectionQ_count_below(el, &ord, a, x) != 0) return false;
    numericQ_selectionQ_subtract(el, &minus, (B_Eq)B_OrdD_intG_witness, a, x);
    return $arrayD_U__getitem_int(a, 0) == 3 && $arrayD_U__getitem_int(a, 2) == 7;
}
