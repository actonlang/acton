// The fixed-width int types int, i32, i16, i8, u64, u32, u16, u8 and u1.
// int.zig has their methods, constructors, str and serialization, x_pow and
// their ZeroDivisionErrors. What C needs inline is here: the box structs,
// the box functions and x_DIV, x_FLOORDIV and x_MOD for / // and %.
//
// A box is allocated pointer-free: the only pointer in it is $class, which
// points to a static method table. Atomic memory is not zeroed, so toB_x
// writes every field and nothing may read the padding. box in int.zig makes
// boxes the same way: keep the two in step. The ints from -5 to 256 share
// the static boxes of B_int_small, made in int.zig and treated as immutable.
// A u1 box holds 0 or 1.
//
// Arithmetic wraps at the width of the type (C is built with -fwrapv).
// The operators // and % truncate like C; for a signed type MIN // -1 is MIN
// and MIN % -1 is 0, where the division would overflow. x_pow raises
// ValueError for a negative exponent. A shift by the width or more, or by a
// negative count, is undefined in generated C; the witness methods in int.zig
// give 0 or the sign fill.

// int

struct B_int {
    struct B_intG_class *$class;
    int64_t val;
};
#define B_intG_GCFIELDS(F, X) F(struct B_int, val, X)
ACTON_GC_CHECK_FIELDS(struct B_int, B_intG_GCFIELDS, 1);

extern const struct B_int B_int_small[262];

static inline B_int toB_int(int64_t n) {
    uint64_t i = (uint64_t)n - (uint64_t)(-5);
    if (i < 262)
        return (B_int)&B_int_small[i];
    B_int res = acton_new(sizeof(struct B_int), &B_intG_methods, GC_I_PTRFREE);
    res->val = n;
    return res;
}

static inline B_int to$int(int64_t n) {
    return toB_int(n);
}

static inline int64_t fromB_int(B_int n) {
    return n->val;
}

static inline bool B_int_bool(B_int n) {
    return n->val != 0;
}

int64_t B_intG_new(B_atom a, B_int base);
void B_intD___serialize__(B_int self, $Serial$state state);
B_int B_intD___deserialize__(B_int self, $Serial$state state);
B_str B_int_str(B_int self);
B_str B_int_repr(B_int self);

int64_t int_pow(int64_t a, int64_t e);

extern struct B_ZeroDivisionError B_int_truediv_zero_error;
extern struct B_ZeroDivisionError B_int_floordiv_zero_error;
extern struct B_ZeroDivisionError B_int_mod_zero_error;

static inline double int_DIV(int64_t a, int64_t b) {
    if (b == 0)
        RAISE_EXC(&B_int_truediv_zero_error);
    return (double)a / (double)b;
}

static inline int64_t int_FLOORDIV(int64_t a, int64_t b) {
    if (b == 0)
        RAISE_EXC(&B_int_floordiv_zero_error);
    return b == -1 ? (int64_t)(0 - (uint64_t)a) : a / b;
}

static inline int64_t int_MOD(int64_t a, int64_t b) {
    if (b == 0)
        RAISE_EXC(&B_int_mod_zero_error);
    return b == -1 ? 0 : a % b;
}

// i32

struct B_i32 {
    struct B_i32G_class *$class;
    int32_t val;
};
#define B_i32G_GCFIELDS(F, X) F(struct B_i32, val, X)
ACTON_GC_CHECK_FIELDS(struct B_i32, B_i32G_GCFIELDS, 1);

static inline B_i32 toB_i32(int32_t n) {
    B_i32 res = acton_new(sizeof(struct B_i32), &B_i32G_methods, GC_I_PTRFREE);
    res->val = n;
    return res;
}

static inline int32_t fromB_i32(B_i32 n) {
    return n->val;
}

static inline bool B_i32_bool(B_i32 n) {
    return n->val != 0;
}

int32_t B_i32G_new(B_atom a, B_int base);
void B_i32D___serialize__(B_i32 self, $Serial$state state);
B_i32 B_i32D___deserialize__(B_i32 self, $Serial$state state);
B_str B_i32_str(B_i32 self);
B_str B_i32_repr(B_i32 self);

int32_t i32_pow(int32_t a, int32_t e);

extern struct B_ZeroDivisionError B_i32_truediv_zero_error;
extern struct B_ZeroDivisionError B_i32_floordiv_zero_error;
extern struct B_ZeroDivisionError B_i32_mod_zero_error;

static inline double i32_DIV(int32_t a, int32_t b) {
    if (b == 0)
        RAISE_EXC(&B_i32_truediv_zero_error);
    return (double)a / (double)b;
}

static inline int32_t i32_FLOORDIV(int32_t a, int32_t b) {
    if (b == 0)
        RAISE_EXC(&B_i32_floordiv_zero_error);
    return b == -1 ? (int32_t)(0 - (uint32_t)a) : a / b;
}

static inline int32_t i32_MOD(int32_t a, int32_t b) {
    if (b == 0)
        RAISE_EXC(&B_i32_mod_zero_error);
    return b == -1 ? 0 : a % b;
}

// i16

struct B_i16 {
    struct B_i16G_class *$class;
    int16_t val;
};
#define B_i16G_GCFIELDS(F, X) F(struct B_i16, val, X)
ACTON_GC_CHECK_FIELDS(struct B_i16, B_i16G_GCFIELDS, 1);

static inline B_i16 toB_i16(int16_t n) {
    B_i16 res = acton_new(sizeof(struct B_i16), &B_i16G_methods, GC_I_PTRFREE);
    res->val = n;
    return res;
}

static inline int16_t fromB_i16(B_i16 n) {
    return n->val;
}

static inline bool B_i16_bool(B_i16 n) {
    return n->val != 0;
}

int16_t B_i16G_new(B_atom a, B_int base);
void B_i16D___serialize__(B_i16 self, $Serial$state state);
B_i16 B_i16D___deserialize__(B_i16 self, $Serial$state state);
B_str B_i16_str(B_i16 self);
B_str B_i16_repr(B_i16 self);

int16_t i16_pow(int16_t a, int16_t e);

extern struct B_ZeroDivisionError B_i16_truediv_zero_error;
extern struct B_ZeroDivisionError B_i16_floordiv_zero_error;
extern struct B_ZeroDivisionError B_i16_mod_zero_error;

static inline double i16_DIV(int16_t a, int16_t b) {
    if (b == 0)
        RAISE_EXC(&B_i16_truediv_zero_error);
    return (double)a / (double)b;
}

static inline int16_t i16_FLOORDIV(int16_t a, int16_t b) {
    if (b == 0)
        RAISE_EXC(&B_i16_floordiv_zero_error);
    return b == -1 ? (int16_t)(0 - (uint16_t)a) : a / b;
}

static inline int16_t i16_MOD(int16_t a, int16_t b) {
    if (b == 0)
        RAISE_EXC(&B_i16_mod_zero_error);
    return b == -1 ? 0 : a % b;
}

// i8

struct B_i8 {
    struct B_i8G_class *$class;
    int8_t val;
};
#define B_i8G_GCFIELDS(F, X) F(struct B_i8, val, X)
ACTON_GC_CHECK_FIELDS(struct B_i8, B_i8G_GCFIELDS, 1);

static inline B_i8 toB_i8(int8_t n) {
    B_i8 res = acton_new(sizeof(struct B_i8), &B_i8G_methods, GC_I_PTRFREE);
    res->val = n;
    return res;
}

static inline int8_t fromB_i8(B_i8 n) {
    return n->val;
}

static inline bool B_i8_bool(B_i8 n) {
    return n->val != 0;
}

int8_t B_i8G_new(B_atom a, B_int base);
void B_i8D___serialize__(B_i8 self, $Serial$state state);
B_i8 B_i8D___deserialize__(B_i8 self, $Serial$state state);
B_str B_i8_str(B_i8 self);
B_str B_i8_repr(B_i8 self);

int8_t i8_pow(int8_t a, int8_t e);

extern struct B_ZeroDivisionError B_i8_truediv_zero_error;
extern struct B_ZeroDivisionError B_i8_floordiv_zero_error;
extern struct B_ZeroDivisionError B_i8_mod_zero_error;

static inline double i8_DIV(int8_t a, int8_t b) {
    if (b == 0)
        RAISE_EXC(&B_i8_truediv_zero_error);
    return (double)a / (double)b;
}

static inline int8_t i8_FLOORDIV(int8_t a, int8_t b) {
    if (b == 0)
        RAISE_EXC(&B_i8_floordiv_zero_error);
    return b == -1 ? (int8_t)(0 - (uint8_t)a) : a / b;
}

static inline int8_t i8_MOD(int8_t a, int8_t b) {
    if (b == 0)
        RAISE_EXC(&B_i8_mod_zero_error);
    return b == -1 ? 0 : a % b;
}

// u64

struct B_u64 {
    struct B_u64G_class *$class;
    uint64_t val;
};
#define B_u64G_GCFIELDS(F, X) F(struct B_u64, val, X)
ACTON_GC_CHECK_FIELDS(struct B_u64, B_u64G_GCFIELDS, 1);

static inline B_u64 toB_u64(uint64_t n) {
    B_u64 res = acton_new(sizeof(struct B_u64), &B_u64G_methods, GC_I_PTRFREE);
    res->val = n;
    return res;
}

static inline uint64_t fromB_u64(B_u64 n) {
    return n->val;
}

static inline bool B_u64_bool(B_u64 n) {
    return n->val != 0;
}

uint64_t B_u64G_new(B_atom a, B_int base);
void B_u64D___serialize__(B_u64 self, $Serial$state state);
B_u64 B_u64D___deserialize__(B_u64 self, $Serial$state state);
B_str B_u64_str(B_u64 self);
B_str B_u64_repr(B_u64 self);

uint64_t u64_pow(uint64_t a, uint64_t e);

extern struct B_ZeroDivisionError B_u64_truediv_zero_error;
extern struct B_ZeroDivisionError B_u64_floordiv_zero_error;
extern struct B_ZeroDivisionError B_u64_mod_zero_error;

static inline double u64_DIV(uint64_t a, uint64_t b) {
    if (b == 0)
        RAISE_EXC(&B_u64_truediv_zero_error);
    return (double)a / (double)b;
}

static inline uint64_t u64_FLOORDIV(uint64_t a, uint64_t b) {
    if (b == 0)
        RAISE_EXC(&B_u64_floordiv_zero_error);
    return a / b;
}

static inline uint64_t u64_MOD(uint64_t a, uint64_t b) {
    if (b == 0)
        RAISE_EXC(&B_u64_mod_zero_error);
    return a % b;
}

// u32

struct B_u32 {
    struct B_u32G_class *$class;
    uint32_t val;
};
#define B_u32G_GCFIELDS(F, X) F(struct B_u32, val, X)
ACTON_GC_CHECK_FIELDS(struct B_u32, B_u32G_GCFIELDS, 1);

static inline B_u32 toB_u32(uint32_t n) {
    B_u32 res = acton_new(sizeof(struct B_u32), &B_u32G_methods, GC_I_PTRFREE);
    res->val = n;
    return res;
}

static inline uint32_t fromB_u32(B_u32 n) {
    return n->val;
}

static inline bool B_u32_bool(B_u32 n) {
    return n->val != 0;
}

uint32_t B_u32G_new(B_atom a, B_int base);
void B_u32D___serialize__(B_u32 self, $Serial$state state);
B_u32 B_u32D___deserialize__(B_u32 self, $Serial$state state);
B_str B_u32_str(B_u32 self);
B_str B_u32_repr(B_u32 self);

uint32_t u32_pow(uint32_t a, uint32_t e);

extern struct B_ZeroDivisionError B_u32_truediv_zero_error;
extern struct B_ZeroDivisionError B_u32_floordiv_zero_error;
extern struct B_ZeroDivisionError B_u32_mod_zero_error;

static inline double u32_DIV(uint32_t a, uint32_t b) {
    if (b == 0)
        RAISE_EXC(&B_u32_truediv_zero_error);
    return (double)a / (double)b;
}

static inline uint32_t u32_FLOORDIV(uint32_t a, uint32_t b) {
    if (b == 0)
        RAISE_EXC(&B_u32_floordiv_zero_error);
    return a / b;
}

static inline uint32_t u32_MOD(uint32_t a, uint32_t b) {
    if (b == 0)
        RAISE_EXC(&B_u32_mod_zero_error);
    return a % b;
}

// u16

struct B_u16 {
    struct B_u16G_class *$class;
    uint16_t val;
};
#define B_u16G_GCFIELDS(F, X) F(struct B_u16, val, X)
ACTON_GC_CHECK_FIELDS(struct B_u16, B_u16G_GCFIELDS, 1);

static inline B_u16 toB_u16(uint16_t n) {
    B_u16 res = acton_new(sizeof(struct B_u16), &B_u16G_methods, GC_I_PTRFREE);
    res->val = n;
    return res;
}

static inline uint16_t fromB_u16(B_u16 n) {
    return n->val;
}

static inline bool B_u16_bool(B_u16 n) {
    return n->val != 0;
}

uint16_t B_u16G_new(B_atom a, B_int base);
void B_u16D___serialize__(B_u16 self, $Serial$state state);
B_u16 B_u16D___deserialize__(B_u16 self, $Serial$state state);
B_str B_u16_str(B_u16 self);
B_str B_u16_repr(B_u16 self);

uint16_t u16_pow(uint16_t a, uint16_t e);

extern struct B_ZeroDivisionError B_u16_truediv_zero_error;
extern struct B_ZeroDivisionError B_u16_floordiv_zero_error;
extern struct B_ZeroDivisionError B_u16_mod_zero_error;

static inline double u16_DIV(uint16_t a, uint16_t b) {
    if (b == 0)
        RAISE_EXC(&B_u16_truediv_zero_error);
    return (double)a / (double)b;
}

static inline uint16_t u16_FLOORDIV(uint16_t a, uint16_t b) {
    if (b == 0)
        RAISE_EXC(&B_u16_floordiv_zero_error);
    return a / b;
}

static inline uint16_t u16_MOD(uint16_t a, uint16_t b) {
    if (b == 0)
        RAISE_EXC(&B_u16_mod_zero_error);
    return a % b;
}

// u8

struct B_u8 {
    struct B_u8G_class *$class;
    uint8_t val;
};
#define B_u8G_GCFIELDS(F, X) F(struct B_u8, val, X)
ACTON_GC_CHECK_FIELDS(struct B_u8, B_u8G_GCFIELDS, 1);

static inline B_u8 toB_u8(uint8_t n) {
    B_u8 res = acton_new(sizeof(struct B_u8), &B_u8G_methods, GC_I_PTRFREE);
    res->val = n;
    return res;
}

static inline uint8_t fromB_u8(B_u8 n) {
    return n->val;
}

static inline bool B_u8_bool(B_u8 n) {
    return n->val != 0;
}

uint8_t B_u8G_new(B_atom a, B_int base);
void B_u8D___serialize__(B_u8 self, $Serial$state state);
B_u8 B_u8D___deserialize__(B_u8 self, $Serial$state state);
B_str B_u8_str(B_u8 self);
B_str B_u8_repr(B_u8 self);

uint8_t u8_pow(uint8_t a, uint8_t e);

extern struct B_ZeroDivisionError B_u8_truediv_zero_error;
extern struct B_ZeroDivisionError B_u8_floordiv_zero_error;
extern struct B_ZeroDivisionError B_u8_mod_zero_error;

static inline double u8_DIV(uint8_t a, uint8_t b) {
    if (b == 0)
        RAISE_EXC(&B_u8_truediv_zero_error);
    return (double)a / (double)b;
}

static inline uint8_t u8_FLOORDIV(uint8_t a, uint8_t b) {
    if (b == 0)
        RAISE_EXC(&B_u8_floordiv_zero_error);
    return a / b;
}

static inline uint8_t u8_MOD(uint8_t a, uint8_t b) {
    if (b == 0)
        RAISE_EXC(&B_u8_mod_zero_error);
    return a % b;
}

// u1

struct B_u1 {
    struct B_u1G_class *$class;
    uint8_t val;
};
#define B_u1G_GCFIELDS(F, X) F(struct B_u1, val, X)
ACTON_GC_CHECK_FIELDS(struct B_u1, B_u1G_GCFIELDS, 1);

static inline B_u1 toB_u1(uint8_t n) {
    B_u1 res = acton_new(sizeof(struct B_u1), &B_u1G_methods, GC_I_PTRFREE);
    res->val = n & 1;
    return res;
}

static inline uint8_t fromB_u1(B_u1 n) {
    return n->val;
}

static inline bool B_u1_bool(B_u1 n) {
    return n->val != 0;
}

uint8_t B_u1G_new(B_atom a, B_int base);
void B_u1D___serialize__(B_u1 self, $Serial$state state);
B_u1 B_u1D___deserialize__(B_u1 self, $Serial$state state);
B_str B_u1_str(B_u1 self);
B_str B_u1_repr(B_u1 self);

uint8_t u1_pow(uint8_t a, uint8_t e);

extern struct B_ZeroDivisionError B_u1_truediv_zero_error;
extern struct B_ZeroDivisionError B_u1_floordiv_zero_error;
extern struct B_ZeroDivisionError B_u1_mod_zero_error;

static inline double u1_DIV(uint8_t a, uint8_t b) {
    if (b == 0)
        RAISE_EXC(&B_u1_truediv_zero_error);
    return (double)a / (double)b;
}

static inline uint8_t u1_FLOORDIV(uint8_t a, uint8_t b) {
    if (b == 0)
        RAISE_EXC(&B_u1_floordiv_zero_error);
    return a / b;
}

static inline uint8_t u1_MOD(uint8_t a, uint8_t b) {
    if (b == 0)
        RAISE_EXC(&B_u1_mod_zero_error);
    return a % b;
}

// int.zig mirrors these C layouts and serializes with these class ids

_Static_assert(INT_ID == 2 && I32_ID == 56 && I16_ID == 55 && I8_ID == 54, "int.zig: class ids");
_Static_assert(U64_ID == 62 && U32_ID == 61 && U16_ID == 60 && U8_ID == 59 && U1_ID == 58, "int.zig: class ids");
_Static_assert(offsetof(struct B_tuple, size) == 8, "int.zig: Tuple");
_Static_assert(offsetof(struct B_tuple, components) == 16, "int.zig: Tuple");
_Static_assert(offsetof(struct B_bigint, val.n) == 8, "int.zig: Bigint");
_Static_assert(offsetof(struct B_bigint, val.size) == 16, "int.zig: Bigint");
_Static_assert(offsetof(struct B_hasher, _hasher) == 8, "int.zig: Hasher");
_Static_assert(offsetof(struct B_complex, val) == 8, "int.zig: Complex");
_Static_assert(sizeof(struct B_complex) == 24, "int.zig: Complex");
_Static_assert(offsetof(struct B_ZeroDivisionError, error_message) == 8, "int.zig: ExceptionObject");
_Static_assert(offsetof(struct B_ZeroDivisionError, _exception_show) == 16, "int.zig: ExceptionObject");
_Static_assert(sizeof(struct B_ZeroDivisionError) == 24, "int.zig: ExceptionObject");
_Static_assert(offsetof(struct B_ValueError, error_message) == 8, "int.zig: ExceptionObject");
_Static_assert(offsetof(struct B_ValueError, _exception_show) == 16, "int.zig: ExceptionObject");
_Static_assert(offsetof(struct B_RealG_class, __fromatom__) == 96, "int.zig: ProtocolClass");
_Static_assert(offsetof(struct B_IntegralG_class, __fromatom__) == 96, "int.zig: ProtocolClass");
_Static_assert(offsetof(acton__allocator_t, malloc_atomic) == 16, "int.zig: Allocator");
