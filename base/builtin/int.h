// The fixed-width int types int, i32, i16, i8, u64, u32, u16, u8 and u1. Their
// methods, constructors, str and serialization are in int.zig, their
// ZeroDivisionErrors in int.c. What generated code uses is here: the box
// structs, the box functions, which it inlines, and the x_DIV, x_FLOORDIV and
// x_MOD macros of its / // and %.

// The shared boxes of the ints from B_INT_SMALL_MIN to B_INT_SMALL_MAX, made
// in int.zig, which keeps the same bounds. They are treated as immutable (see
// the constructor TODO in int.zig) and contain no pointers to GC memory.
#define B_INT_SMALL_MIN (-5)
#define B_INT_SMALL_MAX 256

// The functions and errors of int type T, which holds its value as ctype
#define B_FIXED_INT_DECLS(T, ctype)                                          \
    static inline ctype fromB_##T(B_##T n) {                                 \
        return n->val;                                                       \
    }                                                                        \
    static inline bool B_##T##_bool(B_##T n) {                               \
        return n->val != 0;                                                  \
    }                                                                        \
    ctype B_##T##G_new(B_atom a, B_int base);                                \
    void B_##T##D___serialize__(B_##T self, $Serial$state state);            \
    B_##T B_##T##D___deserialize__(B_##T self, $Serial$state state);         \
    /* Wraps like the other operators; a negative exponent raises */         \
    /* ValueError */                                                         \
    ctype T##_pow(ctype a, ctype e);                                         \
    B_str B_##T##_str(B_##T self);                                           \
    B_str B_##T##_repr(B_##T self);                                          \
    extern struct B_ZeroDivisionError B_##T##_truediv_zero_error;            \
    extern struct B_ZeroDivisionError B_##T##_floordiv_zero_error;           \
    extern struct B_ZeroDivisionError B_##T##_mod_zero_error;

// Boxes are allocated pointer-free: the only pointer in them is $class, which
// points to a static method table. Atomic memory is not zeroed, so toB_T
// writes every field and nothing may read the padding. box in int.zig makes
// boxes the same way: keep the two in step.
struct B_int {
    struct B_intG_class *$class;
    int64_t val;
};

extern const struct B_int B_int_small[B_INT_SMALL_MAX - B_INT_SMALL_MIN + 1];

static inline B_int toB_int(int64_t n) {
    uint64_t index = (uint64_t)n - (uint64_t)B_INT_SMALL_MIN;
    if (index < sizeof B_int_small / sizeof B_int_small[0])
        return (B_int)&B_int_small[index];
    B_int res = acton_malloc_atomic(sizeof(struct B_int));
    res->$class = &B_intG_methods;
    res->val = n;
    return res;
}

static inline B_int to$int(int64_t n) {
    return toB_int(n);
}

B_FIXED_INT_DECLS(int, int64_t)

// The box struct, toB_T and the declarations of the other int types. A u1
// box holds 0 or 1: norm is `& 1` for u1 and empty for the others.
#define B_FIXED_INT(T, ctype, norm)                                          \
    struct B_##T {                                                           \
        struct B_##T##G_class *$class;                                       \
        ctype val;                                                           \
    };                                                                       \
    static inline B_##T toB_##T(ctype n) {                                   \
        B_##T res = acton_malloc_atomic(sizeof(struct B_##T));               \
        res->$class = &B_##T##G_methods;                                     \
        res->val = n norm;                                                   \
        return res;                                                          \
    }                                                                        \
    B_FIXED_INT_DECLS(T, ctype)

B_FIXED_INT(i32, int32_t, )
B_FIXED_INT(i16, int16_t, )
B_FIXED_INT(i8, int8_t, )
B_FIXED_INT(u64, uint64_t, )
B_FIXED_INT(u32, uint32_t, )
B_FIXED_INT(u16, uint16_t, )
B_FIXED_INT(u8, uint8_t, )
B_FIXED_INT(u1, uint8_t, & 1)

// a / b, a // b and a % b of the fixed-width ints. // and % truncate like C.
// For a signed type MIN // -1 wraps to MIN like the other operators and
// MIN % -1 is 0, where x86-64 idiv would trap.
#define B_FIXED_DIV(a, b, err)       ({ if ((b) == 0) RAISE_EXC(err); (double)(a) / (double)(b); })
#define B_SIGNED_FLOORDIV(a, b, err) ({ if ((b) == 0) RAISE_EXC(err); (b) == -1 ? -(a) : (a) / (b); })
#define B_SIGNED_MOD(a, b, err)      ({ if ((b) == 0) RAISE_EXC(err); (b) == -1 ? 0 : (a) % (b); })
#define B_UNSIGNED_FLOORDIV(a, b, err) ({ if ((b) == 0) RAISE_EXC(err); (a) / (b); })
#define B_UNSIGNED_MOD(a, b, err)      ({ if ((b) == 0) RAISE_EXC(err); (a) % (b); })

#define int_DIV(a, b)      B_FIXED_DIV(a, b, &B_int_truediv_zero_error)
#define int_FLOORDIV(a, b) B_SIGNED_FLOORDIV(a, b, &B_int_floordiv_zero_error)
#define int_MOD(a, b)      B_SIGNED_MOD(a, b, &B_int_mod_zero_error)
#define i32_DIV(a, b)      B_FIXED_DIV(a, b, &B_i32_truediv_zero_error)
#define i32_FLOORDIV(a, b) B_SIGNED_FLOORDIV(a, b, &B_i32_floordiv_zero_error)
#define i32_MOD(a, b)      B_SIGNED_MOD(a, b, &B_i32_mod_zero_error)
#define i16_DIV(a, b)      B_FIXED_DIV(a, b, &B_i16_truediv_zero_error)
#define i16_FLOORDIV(a, b) B_SIGNED_FLOORDIV(a, b, &B_i16_floordiv_zero_error)
#define i16_MOD(a, b)      B_SIGNED_MOD(a, b, &B_i16_mod_zero_error)
#define i8_DIV(a, b)       B_FIXED_DIV(a, b, &B_i8_truediv_zero_error)
#define i8_FLOORDIV(a, b)  B_SIGNED_FLOORDIV(a, b, &B_i8_floordiv_zero_error)
#define i8_MOD(a, b)       B_SIGNED_MOD(a, b, &B_i8_mod_zero_error)
#define u64_DIV(a, b)      B_FIXED_DIV(a, b, &B_u64_truediv_zero_error)
#define u64_FLOORDIV(a, b) B_UNSIGNED_FLOORDIV(a, b, &B_u64_floordiv_zero_error)
#define u64_MOD(a, b)      B_UNSIGNED_MOD(a, b, &B_u64_mod_zero_error)
#define u32_DIV(a, b)      B_FIXED_DIV(a, b, &B_u32_truediv_zero_error)
#define u32_FLOORDIV(a, b) B_UNSIGNED_FLOORDIV(a, b, &B_u32_floordiv_zero_error)
#define u32_MOD(a, b)      B_UNSIGNED_MOD(a, b, &B_u32_mod_zero_error)
#define u16_DIV(a, b)      B_FIXED_DIV(a, b, &B_u16_truediv_zero_error)
#define u16_FLOORDIV(a, b) B_UNSIGNED_FLOORDIV(a, b, &B_u16_floordiv_zero_error)
#define u16_MOD(a, b)      B_UNSIGNED_MOD(a, b, &B_u16_mod_zero_error)
#define u8_DIV(a, b)       B_FIXED_DIV(a, b, &B_u8_truediv_zero_error)
#define u8_FLOORDIV(a, b)  B_UNSIGNED_FLOORDIV(a, b, &B_u8_floordiv_zero_error)
#define u8_MOD(a, b)       B_UNSIGNED_MOD(a, b, &B_u8_mod_zero_error)
#define u1_DIV(a, b)       B_FIXED_DIV(a, b, &B_u1_truediv_zero_error)
#define u1_FLOORDIV(a, b)  B_UNSIGNED_FLOORDIV(a, b, &B_u1_floordiv_zero_error)
#define u1_MOD(a, b)       B_UNSIGNED_MOD(a, b, &B_u1_mod_zero_error)

// For int.zig
B_complex int_complex(double x);
$WORD int_real_fromatom(B_Real wit, B_atom a);
$WORD int_integral_fromatom(B_Integral wit, B_atom a);
_Noreturn void int_raise_negative_exponent(const char *type, int64_t e);
_Noreturn void int_raise_out_of_range(const char *type, B_bigint b);
