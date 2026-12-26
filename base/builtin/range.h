// The type range. range.zig has its constructor, __init__, __next__, str and
// serialization. What C needs inline is here: the struct and what a for loop
// over a range in generated C calls, $rangeD_U_init, $rangeD_U_new and
// $rangeD_U__next_i64.
//
// A range holds the next value less step, the step and the number of values
// left. It holds no heap pointers, so it is allocated pointer-free and not
// zeroed: $rangeD_U_init writes every field. init in range.zig does the
// same: keep the two in step.

struct B_range {
    struct B_rangeG_class *$class;
    int64_t nxt;
    int64_t step;
    int64_t remaining;
};
#define B_rangeG_GCFIELDS(F, X) \
    F(struct B_range, nxt, X)   \
    F(struct B_range, step, X)  \
    F(struct B_range, remaining, X)
ACTON_GC_CHECK_FIELDS(struct B_range, B_rangeG_GCFIELDS, 1);

extern struct B_ValueError B_range_zero_step_error;

static inline void $rangeD_U_init(B_range self, int64_t start, int64_t stop, int64_t step) {
    if (step == 0) {
        RAISE_EXC(&B_range_zero_step_error);
    }

    self->$class = &B_rangeG_methods;
    self->step = step;
    int64_t distance = stop - start;
    self->nxt = start - step; // __next__ will add step
    self->remaining = step > 0
        ? (distance > 0 ? distance / step + (distance % step != 0) : 0)
        : (distance < 0 ? distance / step + (distance % step != 0) : 0);
}

static inline B_range $rangeD_U_new(int64_t start, int64_t stop, int64_t step) {
    B_range self = acton_new(sizeof(struct B_range), &B_rangeG_methods, GC_I_PTRFREE);
    $rangeD_U_init(self, start, stop, step);
    return self;
}

static inline bool $rangeD_U__next_i64(B_range self, int64_t *out) {
    if (self->remaining-- <= 0)
        return false;
    *out = self->nxt += self->step;
    return true;
}

bool B_rangeD___next__(B_range self, $WORD *out);
void B_rangeD___serialize__(B_range self, $Serial$state state);
B_range B_rangeD___deserialize__(B_range self, $Serial$state state);
bool B_range_bool(B_range self);
B_str B_range_str(B_range self);
B_str B_range_repr(B_range self);
