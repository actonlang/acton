// The type slice. slice.zig has normalize_slice, which the sequences call to
// slice, and the constructor, __init__, str and serialization of slice.

struct B_slice {
  struct B_sliceG_class *$class;
  int64_t *start;
  int64_t *stop;
  int64_t *step;
};
#define B_sliceG_GCFIELDS(F, X) \
    F(struct B_slice, start, X) \
    F(struct B_slice, stop, X)  \
    F(struct B_slice, step, X)
ACTON_GC_CHECK_FIELDS(struct B_slice, B_sliceG_GCFIELDS, 1);

// Normalizes slc for a sequence of len elements: 0 <= *start <= len is the
// starting position, 0 <= *stop <= len the ending position, not included,
// *step the step size, which may be negative, and *slen the number of
// elements in the slice. A step of 0 raises ValueError.
void normalize_slice(B_slice slc, int64_t len, int64_t *slen, int64_t *start, int64_t *stop, int64_t *step);

void B_sliceD___serialize__(B_slice self, $Serial$state state);
B_slice B_sliceD___deserialize__(B_slice self, $Serial$state state);
bool B_slice_bool(B_slice self);
B_str B_slice_str(B_slice self);
B_str B_slice_repr(B_slice self);
