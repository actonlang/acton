// FixedArray, a class written in C to the compiler, with its methods in
// fixedarray.ext.zig: its struct and field list, and the serialization
// that the methods table names
#define stdQ_fixedarrayQ_FixedArrayG_CUSTOM_SERIALIZATION

struct stdQ_fixedarrayQ_FixedArray {
    struct stdQ_fixedarrayQ_FixedArrayG_class *$class;
    B_ArrayElement W_ArrayElementD_A;
    B_array storage;
};
#define stdQ_fixedarrayQ_FixedArrayG_GCFIELDS(F, X) \
    F(struct stdQ_fixedarrayQ_FixedArray, W_ArrayElementD_A, X) \
    F(struct stdQ_fixedarrayQ_FixedArray, storage, X)

void stdQ_fixedarrayQ_FixedArrayD___serialize__(struct stdQ_fixedarrayQ_FixedArray *self, $Serial$state state);
struct stdQ_fixedarrayQ_FixedArray *stdQ_fixedarrayQ_FixedArrayD___deserialize__(
    struct stdQ_fixedarrayQ_FixedArray *self, $Serial$state state);
