/* Acton impl hash: test-hash */
#include "rts/common.h"
#include "out/types/gc_field_lists.h"
static const struct B_str gc_field_listsQ_str$0 = {&B_strG_methods, 5, 5, (unsigned char *)"fault"};
struct gc_field_listsQ_L_1pure;
typedef struct gc_field_listsQ_L_1pure *gc_field_listsQ_L_1pure;
struct gc_field_listsQ_L_1pureG_class {
    char *$name;
    GC_word $GCdescr;
    int $class_id;
    $SuperG_class $superclass;
    B_NoneType (*__init__) (gc_field_listsQ_L_1pure, int64_t, B_str);
    void (*__serialize__) (gc_field_listsQ_L_1pure, $Serial$state);
    gc_field_listsQ_L_1pure (*__deserialize__) (gc_field_listsQ_L_1pure, $Serial$state);
    $R (*__call__) (gc_field_listsQ_L_1pure, $Cont);
    B_tuple (*__eval__) (gc_field_listsQ_L_1pure);
};
struct gc_field_listsQ_L_1pure {
    struct gc_field_listsQ_L_1pureG_class *$class;
    int64_t k;
    B_str s;
};
#define gc_field_listsQ_L_1pureG_GCFIELDS($F, $X) \
    $F(struct gc_field_listsQ_L_1pure, k, $X) \
    $F(struct gc_field_listsQ_L_1pure, s, $X)
#define gc_field_listsQ_L_1pureG_GCKIND ACTON_GC_KIND(struct gc_field_listsQ_L_1pure, gc_field_listsQ_L_1pureG_GCFIELDS)
extern struct gc_field_listsQ_L_1pureG_class gc_field_listsQ_L_1pureG_methods;
gc_field_listsQ_L_1pure gc_field_listsQ_L_1pureG_new(int64_t, B_str);
B_tuple gc_field_listsQ_L_1pureD___eval__(gc_field_listsQ_L_1pure L_self);
struct gc_field_listsQ_L_2proc;
struct gc_field_listsQ_L_7Cont;
struct gc_field_listsQ_L_8Cont;
struct gc_field_listsQ_L_9Cont;
struct gc_field_listsQ_L_10Cont;
struct gc_field_listsQ_L_11proc;
typedef struct gc_field_listsQ_L_2proc *gc_field_listsQ_L_2proc;
typedef struct gc_field_listsQ_L_7Cont *gc_field_listsQ_L_7Cont;
typedef struct gc_field_listsQ_L_8Cont *gc_field_listsQ_L_8Cont;
typedef struct gc_field_listsQ_L_9Cont *gc_field_listsQ_L_9Cont;
typedef struct gc_field_listsQ_L_10Cont *gc_field_listsQ_L_10Cont;
typedef struct gc_field_listsQ_L_11proc *gc_field_listsQ_L_11proc;
struct gc_field_listsQ_L_2procG_class {
    char *$name;
    GC_word $GCdescr;
    int $class_id;
    $SuperG_class $superclass;
    B_NoneType (*__init__) (gc_field_listsQ_L_2proc, gc_field_listsQ_Worker, int64_t);
    void (*__serialize__) (gc_field_listsQ_L_2proc, $Serial$state);
    gc_field_listsQ_L_2proc (*__deserialize__) (gc_field_listsQ_L_2proc, $Serial$state);
    $R (*__call__) (gc_field_listsQ_L_2proc, $Cont);
};
struct gc_field_listsQ_L_2proc {
    struct gc_field_listsQ_L_2procG_class *$class;
    gc_field_listsQ_Worker self;
    int64_t n;
};
#define gc_field_listsQ_L_2procG_GCFIELDS($F, $X) \
    $F(struct gc_field_listsQ_L_2proc, self, $X) \
    $F(struct gc_field_listsQ_L_2proc, n, $X)
#define gc_field_listsQ_L_2procG_GCKIND ACTON_GC_KIND(struct gc_field_listsQ_L_2proc, gc_field_listsQ_L_2procG_GCFIELDS)
$R gc_field_listsQ_L_3C_2cont (gc_field_listsQ_Counter, int64_t, $Cont, B_NoneType);
struct gc_field_listsQ_L_7ContG_class {
    char *$name;
    GC_word $GCdescr;
    int $class_id;
    $SuperG_class $superclass;
    B_NoneType (*__init__) (gc_field_listsQ_L_7Cont, int64_t, B_Iterator, gc_field_listsQ_Counter, $Cont);
    void (*__serialize__) (gc_field_listsQ_L_7Cont, $Serial$state);
    gc_field_listsQ_L_7Cont (*__deserialize__) (gc_field_listsQ_L_7Cont, $Serial$state);
    $R (*__call__) (gc_field_listsQ_L_7Cont, B_NoneType);
};
struct gc_field_listsQ_L_7Cont {
    struct gc_field_listsQ_L_7ContG_class *$class;
    int64_t total;
    B_Iterator N_2iter;
    gc_field_listsQ_Counter self;
    $Cont C_cont;
};
#define gc_field_listsQ_L_7ContG_GCFIELDS($F, $X) \
    $F(struct gc_field_listsQ_L_7Cont, total, $X) \
    $F(struct gc_field_listsQ_L_7Cont, N_2iter, $X) \
    $F(struct gc_field_listsQ_L_7Cont, self, $X) \
    $F(struct gc_field_listsQ_L_7Cont, C_cont, $X)
#define gc_field_listsQ_L_7ContG_GCKIND ACTON_GC_KIND(struct gc_field_listsQ_L_7Cont, gc_field_listsQ_L_7ContG_GCFIELDS)
$R gc_field_listsQ_L_6C_8cont (B_Iterator, gc_field_listsQ_Counter, $Cont, int64_t, int64_t);
struct gc_field_listsQ_L_8ContG_class {
    char *$name;
    GC_word $GCdescr;
    int $class_id;
    $SuperG_class $superclass;
    B_NoneType (*__init__) (gc_field_listsQ_L_8Cont, int64_t, B_Iterator, gc_field_listsQ_Counter, $Cont);
    void (*__serialize__) (gc_field_listsQ_L_8Cont, $Serial$state);
    gc_field_listsQ_L_8Cont (*__deserialize__) (gc_field_listsQ_L_8Cont, $Serial$state);
    $R (*__call__) (gc_field_listsQ_L_8Cont, B_int);
};
struct gc_field_listsQ_L_8Cont {
    struct gc_field_listsQ_L_8ContG_class *$class;
    int64_t total;
    B_Iterator N_2iter;
    gc_field_listsQ_Counter self;
    $Cont C_cont;
};
#define gc_field_listsQ_L_8ContG_GCFIELDS($F, $X) \
    $F(struct gc_field_listsQ_L_8Cont, total, $X) \
    $F(struct gc_field_listsQ_L_8Cont, N_2iter, $X) \
    $F(struct gc_field_listsQ_L_8Cont, self, $X) \
    $F(struct gc_field_listsQ_L_8Cont, C_cont, $X)
#define gc_field_listsQ_L_8ContG_GCKIND ACTON_GC_KIND(struct gc_field_listsQ_L_8Cont, gc_field_listsQ_L_8ContG_GCFIELDS)
struct gc_field_listsQ_L_9ContG_class {
    char *$name;
    GC_word $GCdescr;
    int $class_id;
    $SuperG_class $superclass;
    B_NoneType (*__init__) (gc_field_listsQ_L_9Cont, gc_field_listsQ_Counter, int64_t, $Cont);
    void (*__serialize__) (gc_field_listsQ_L_9Cont, $Serial$state);
    gc_field_listsQ_L_9Cont (*__deserialize__) (gc_field_listsQ_L_9Cont, $Serial$state);
    $R (*__call__) (gc_field_listsQ_L_9Cont, B_NoneType);
};
struct gc_field_listsQ_L_9Cont {
    struct gc_field_listsQ_L_9ContG_class *$class;
    gc_field_listsQ_Counter self;
    int64_t total;
    $Cont C_cont;
};
#define gc_field_listsQ_L_9ContG_GCFIELDS($F, $X) \
    $F(struct gc_field_listsQ_L_9Cont, self, $X) \
    $F(struct gc_field_listsQ_L_9Cont, total, $X) \
    $F(struct gc_field_listsQ_L_9Cont, C_cont, $X)
#define gc_field_listsQ_L_9ContG_GCKIND ACTON_GC_KIND(struct gc_field_listsQ_L_9Cont, gc_field_listsQ_L_9ContG_GCFIELDS)
$R gc_field_listsQ_L_5C_6cont (B_Iterator, gc_field_listsQ_Counter, $Cont, B_NoneType, int64_t);
struct gc_field_listsQ_L_10ContG_class {
    char *$name;
    GC_word $GCdescr;
    int $class_id;
    $SuperG_class $superclass;
    B_NoneType (*__init__) (gc_field_listsQ_L_10Cont, int64_t, B_Iterator, gc_field_listsQ_Counter, $Cont);
    void (*__serialize__) (gc_field_listsQ_L_10Cont, $Serial$state);
    gc_field_listsQ_L_10Cont (*__deserialize__) (gc_field_listsQ_L_10Cont, $Serial$state);
    $R (*__call__) (gc_field_listsQ_L_10Cont, B_NoneType);
};
struct gc_field_listsQ_L_10Cont {
    struct gc_field_listsQ_L_10ContG_class *$class;
    int64_t total;
    B_Iterator N_2iter;
    gc_field_listsQ_Counter self;
    $Cont C_cont;
};
#define gc_field_listsQ_L_10ContG_GCFIELDS($F, $X) \
    $F(struct gc_field_listsQ_L_10Cont, total, $X) \
    $F(struct gc_field_listsQ_L_10Cont, N_2iter, $X) \
    $F(struct gc_field_listsQ_L_10Cont, self, $X) \
    $F(struct gc_field_listsQ_L_10Cont, C_cont, $X)
#define gc_field_listsQ_L_10ContG_GCKIND ACTON_GC_KIND(struct gc_field_listsQ_L_10Cont, gc_field_listsQ_L_10ContG_GCFIELDS)
$R gc_field_listsQ_L_4C_4loop (B_Iterator, gc_field_listsQ_Counter, $Cont, B_NoneType, int64_t);
struct gc_field_listsQ_L_11procG_class {
    char *$name;
    GC_word $GCdescr;
    int $class_id;
    $SuperG_class $superclass;
    B_NoneType (*__init__) (gc_field_listsQ_L_11proc, gc_field_listsQ_Counter, int64_t);
    void (*__serialize__) (gc_field_listsQ_L_11proc, $Serial$state);
    gc_field_listsQ_L_11proc (*__deserialize__) (gc_field_listsQ_L_11proc, $Serial$state);
    $R (*__call__) (gc_field_listsQ_L_11proc, $Cont);
};
struct gc_field_listsQ_L_11proc {
    struct gc_field_listsQ_L_11procG_class *$class;
    gc_field_listsQ_Counter self;
    int64_t n;
};
#define gc_field_listsQ_L_11procG_GCFIELDS($F, $X) \
    $F(struct gc_field_listsQ_L_11proc, self, $X) \
    $F(struct gc_field_listsQ_L_11proc, n, $X)
#define gc_field_listsQ_L_11procG_GCKIND ACTON_GC_KIND(struct gc_field_listsQ_L_11proc, gc_field_listsQ_L_11procG_GCFIELDS)
extern struct gc_field_listsQ_L_2procG_class gc_field_listsQ_L_2procG_methods;
gc_field_listsQ_L_2proc gc_field_listsQ_L_2procG_new(gc_field_listsQ_Worker, int64_t);
$R gc_field_listsQ_L_2procD___call__(gc_field_listsQ_L_2proc L_self, $Cont C_cont);
extern struct gc_field_listsQ_L_7ContG_class gc_field_listsQ_L_7ContG_methods;
gc_field_listsQ_L_7Cont gc_field_listsQ_L_7ContG_new(int64_t, B_Iterator, gc_field_listsQ_Counter, $Cont);
$R gc_field_listsQ_L_7ContD___call__(gc_field_listsQ_L_7Cont L_self, B_NoneType G_skip);
extern struct gc_field_listsQ_L_8ContG_class gc_field_listsQ_L_8ContG_methods;
gc_field_listsQ_L_8Cont gc_field_listsQ_L_8ContG_new(int64_t, B_Iterator, gc_field_listsQ_Counter, $Cont);
$R gc_field_listsQ_L_8ContD___call__(gc_field_listsQ_L_8Cont L_self, B_int C_9res);
extern struct gc_field_listsQ_L_9ContG_class gc_field_listsQ_L_9ContG_methods;
gc_field_listsQ_L_9Cont gc_field_listsQ_L_9ContG_new(gc_field_listsQ_Counter, int64_t, $Cont);
$R gc_field_listsQ_L_9ContD___call__(gc_field_listsQ_L_9Cont L_self, B_NoneType G_1);
extern struct gc_field_listsQ_L_10ContG_class gc_field_listsQ_L_10ContG_methods;
gc_field_listsQ_L_10Cont gc_field_listsQ_L_10ContG_new(int64_t, B_Iterator, gc_field_listsQ_Counter, $Cont);
$R gc_field_listsQ_L_10ContD___call__(gc_field_listsQ_L_10Cont L_self, B_NoneType G_skip);
extern struct gc_field_listsQ_L_11procG_class gc_field_listsQ_L_11procG_methods;
gc_field_listsQ_L_11proc gc_field_listsQ_L_11procG_new(gc_field_listsQ_Counter, int64_t);
$R gc_field_listsQ_L_11procD___call__(gc_field_listsQ_L_11proc L_self, $Cont C_cont);
#include "test/src/gc_field_lists.ext.c"
ACTON_GC_CHECK_FIELDS(struct gc_field_listsQ_Scalars, gc_field_listsQ_ScalarsG_GCFIELDS, 1);
ACTON_GC_CHECK_FIELDS(struct gc_field_listsQ_Fixed, gc_field_listsQ_FixedG_GCFIELDS, 1);
ACTON_GC_CHECK_FIELDS(struct gc_field_listsQ_Optionals, gc_field_listsQ_OptionalsG_GCFIELDS, 1);
ACTON_GC_CHECK_FIELDS(struct gc_field_listsQ_Point, gc_field_listsQ_PointG_GCFIELDS, 1);
ACTON_GC_CHECK_FIELDS(struct gc_field_listsQ_Holder, gc_field_listsQ_HolderG_GCFIELDS, 1);
ACTON_GC_CHECK_FIELDS(struct gc_field_listsQ_IntHolder, gc_field_listsQ_IntHolderG_GCFIELDS, 1);
ACTON_GC_CHECK_PARENT(struct gc_field_listsQ_IntHolder, gc_field_listsQ_HolderG_GCFIELDS, extra);
ACTON_GC_CHECK_FIELDS(struct gc_field_listsQ_OptHolder, gc_field_listsQ_OptHolderG_GCFIELDS, 1);
ACTON_GC_CHECK_PARENT(struct gc_field_listsQ_OptHolder, gc_field_listsQ_HolderG_GCFIELDS, $optional_gc_field_listsQ_OptHolder_0);
ACTON_GC_CHECK_FIELDS(struct gc_field_listsQ_Pair, gc_field_listsQ_PairG_GCFIELDS, 1);
ACTON_GC_CHECK_FIELDS(struct gc_field_listsQ_Flags, gc_field_listsQ_FlagsG_GCFIELDS, 1);
ACTON_GC_CHECK_FIELDS(struct gc_field_listsQ_Wide, gc_field_listsQ_WideG_GCFIELDS, 2);
ACTON_GC_CHECK_WORDS(struct gc_field_listsQ_Wide, gc_field_listsQ_WideG_GCFIELDS, 1);
ACTON_GC_CHECK_FIELDS(struct gc_field_listsQ_SubOptionals, gc_field_listsQ_SubOptionalsG_GCFIELDS, 1);
ACTON_GC_CHECK_PARENT(struct gc_field_listsQ_SubOptionals, gc_field_listsQ_OptionalsG_GCFIELDS, $optional_gc_field_listsQ_SubOptionals_0);
ACTON_GC_CHECK_FIELDS(struct gc_field_listsQ_Fault, gc_field_listsQ_FaultG_GCFIELDS, 1);
ACTON_GC_CHECK_PARENT(struct gc_field_listsQ_Fault, B_ExceptionG_GCFIELDS, code);
#ifndef gc_field_listsQ_NativeG_GCFIELDS
#error "class Native has its instance struct written in C: define its field list gc_field_listsQ_NativeG_GCFIELDS next to struct gc_field_listsQ_Native (https://acton.guide/ext/integrating_c_library.html#classes-written-in-c)"
#else
ACTON_GC_CHECK_FIELDS(struct gc_field_listsQ_Native, gc_field_listsQ_NativeG_GCFIELDS, 1);
#endif
ACTON_GC_CHECK_FIELDS(struct gc_field_listsQ_L_1pure, gc_field_listsQ_L_1pureG_GCFIELDS, 1);
ACTON_GC_CHECK_FIELDS(struct gc_field_listsQ_L_2proc, gc_field_listsQ_L_2procG_GCFIELDS, 1);
ACTON_GC_CHECK_FIELDS(struct gc_field_listsQ_L_7Cont, gc_field_listsQ_L_7ContG_GCFIELDS, 1);
ACTON_GC_CHECK_FIELDS(struct gc_field_listsQ_L_8Cont, gc_field_listsQ_L_8ContG_GCFIELDS, 1);
ACTON_GC_CHECK_FIELDS(struct gc_field_listsQ_L_9Cont, gc_field_listsQ_L_9ContG_GCFIELDS, 1);
ACTON_GC_CHECK_FIELDS(struct gc_field_listsQ_L_10Cont, gc_field_listsQ_L_10ContG_GCFIELDS, 1);
ACTON_GC_CHECK_FIELDS(struct gc_field_listsQ_L_11proc, gc_field_listsQ_L_11procG_GCFIELDS, 1);
ACTON_GC_CHECK_FIELDS(struct gc_field_listsQ_Worker, gc_field_listsQ_WorkerG_GCFIELDS, 1);
ACTON_GC_CHECK_FIELDS(struct gc_field_listsQ_Counter, gc_field_listsQ_CounterG_GCFIELDS, 1);
ACTON_GC_CHECK_PARENT(struct gc_field_listsQ_Counter, B_ActorG_GCFIELDS, CounterD_gc_field_listsD_wG_capture);
#ifndef gc_field_listsQ_NativeG_GCFIELDS
#define gc_field_listsQ_NativeG_GCFIELDS($F, $X)
#endif
static $R gc_field_listsQ_V_1closure_adapter ($pure V_adapter, $Cont V_1adapter) {
    return $R_CONT(V_1adapter, ((B_value)(($WORD (*) ($WORD))(($pure)(V_adapter))->$class->__eval__)(V_adapter)));
}
B_value gc_field_listsQ_ScalarsD___get_attr__ (gc_field_listsQ_Scalars self, B_str name) {
    if (name->nbytes == sizeof("i") - 1 && memcmp(name->str, "i", sizeof("i") - 1) == 0) {
        return (B_value)toB_int(self->i);
    }
    if (name->nbytes == sizeof("f") - 1 && memcmp(name->str, "f", sizeof("f") - 1) == 0) {
        return (B_value)toB_float(self->f);
    }
    if (name->nbytes == sizeof("b") - 1 && memcmp(name->str, "b", sizeof("b") - 1) == 0) {
        return (B_value)toB_bool(self->b);
    }
    if (name->nbytes == sizeof("s") - 1 && memcmp(name->str, "s", sizeof("s") - 1) == 0) {
        return (B_value)(self->s);
    }
    return B_None;
}
B_NoneType gc_field_listsQ_ScalarsG_init (gc_field_listsQ_Scalars self) {
    return B_None;
}
#line 11 "test/src/gc_field_lists.act"
B_NoneType gc_field_listsQ_ScalarsD___init__ (gc_field_listsQ_Scalars self, int64_t i, B_str s) {
    #line 12 "test/src/gc_field_lists.act"
    ((gc_field_listsQ_Scalars)(self))->i = i;
    #line 13 "test/src/gc_field_lists.act"
    ((gc_field_listsQ_Scalars)(self))->f = 0.5;
    #line 14 "test/src/gc_field_lists.act"
    ((gc_field_listsQ_Scalars)(self))->b = true;
    #line 15 "test/src/gc_field_lists.act"
    ((gc_field_listsQ_Scalars)(self))->s = s;
    return B_None;
}
void gc_field_listsQ_ScalarsD___serialize__ (gc_field_listsQ_Scalars self, $Serial$state state) {
    $val_serialize(I64_ID, &self->i, state);
    $val_serialize(FLOAT_ID, &self->f, state);
    $val_serialize(BOOL_ID, &self->b, state);
    $step_serialize(self->s, state);
}
gc_field_listsQ_Scalars gc_field_listsQ_ScalarsD___deserialize__ (gc_field_listsQ_Scalars self, $Serial$state state) {
    $WORD $tmp;
    if (!self) {
        self = acton_new(sizeof(struct gc_field_listsQ_Scalars), &gc_field_listsQ_ScalarsG_methods, gc_field_listsQ_ScalarsG_GCKIND);
        if (!state) {
            return self;
        }
        $DREGISTER(self, state);
    }
    $tmp = $val_deserialize(state);
    memcpy(&self->i, &$tmp, sizeof(self->i));
    $tmp = $val_deserialize(state);
    memcpy(&self->f, &$tmp, sizeof(self->f));
    $tmp = $val_deserialize(state);
    memcpy(&self->b, &$tmp, sizeof(self->b));
    ACTON_STORE_ATTR(self, s, $step_deserialize(state));
    return self;
}
gc_field_listsQ_Scalars gc_field_listsQ_ScalarsG_new(int64_t G_1, B_str G_2) {
    gc_field_listsQ_Scalars $tmp = acton_new(sizeof(struct gc_field_listsQ_Scalars), &gc_field_listsQ_ScalarsG_methods, gc_field_listsQ_ScalarsG_GCKIND);
    gc_field_listsQ_ScalarsG_methods.G_init($tmp);
    gc_field_listsQ_ScalarsG_methods.__init__($tmp, G_1, G_2);
    return $tmp;
}
struct gc_field_listsQ_ScalarsG_class gc_field_listsQ_ScalarsG_methods;
B_value gc_field_listsQ_FixedD___get_attr__ (gc_field_listsQ_Fixed self, B_str name) {
    if (name->nbytes == sizeof("a") - 1 && memcmp(name->str, "a", sizeof("a") - 1) == 0) {
        return (B_value)toB_i8(self->a);
    }
    if (name->nbytes == sizeof("b") - 1 && memcmp(name->str, "b", sizeof("b") - 1) == 0) {
        return (B_value)toB_i16(self->b);
    }
    if (name->nbytes == sizeof("c") - 1 && memcmp(name->str, "c", sizeof("c") - 1) == 0) {
        return (B_value)toB_i32(self->c);
    }
    if (name->nbytes == sizeof("d") - 1 && memcmp(name->str, "d", sizeof("d") - 1) == 0) {
        return (B_value)toB_u8(self->d);
    }
    if (name->nbytes == sizeof("e") - 1 && memcmp(name->str, "e", sizeof("e") - 1) == 0) {
        return (B_value)toB_u16(self->e);
    }
    if (name->nbytes == sizeof("f") - 1 && memcmp(name->str, "f", sizeof("f") - 1) == 0) {
        return (B_value)toB_u32(self->f);
    }
    if (name->nbytes == sizeof("g") - 1 && memcmp(name->str, "g", sizeof("g") - 1) == 0) {
        return (B_value)toB_u64(self->g);
    }
    if (name->nbytes == sizeof("h") - 1 && memcmp(name->str, "h", sizeof("h") - 1) == 0) {
        return (B_value)toB_u1(self->h);
    }
    if (name->nbytes == sizeof("s") - 1 && memcmp(name->str, "s", sizeof("s") - 1) == 0) {
        return (B_value)(self->s);
    }
    return B_None;
}
B_NoneType gc_field_listsQ_FixedG_init (gc_field_listsQ_Fixed self) {
    return B_None;
}
#line 28 "test/src/gc_field_lists.act"
B_NoneType gc_field_listsQ_FixedD___init__ (gc_field_listsQ_Fixed self, B_str s) {
    #line 29 "test/src/gc_field_lists.act"
    ((gc_field_listsQ_Fixed)(self))->a = ((int8_t)($checked_int_from_i64(1LL, INT8_MIN, INT8_MAX, "i8")));
    #line 30 "test/src/gc_field_lists.act"
    ((gc_field_listsQ_Fixed)(self))->b = ((int16_t)($checked_int_from_i64(2LL, INT16_MIN, INT16_MAX, "i16")));
    #line 31 "test/src/gc_field_lists.act"
    ((gc_field_listsQ_Fixed)(self))->c = ((int32_t)($checked_int_from_i64(3LL, INT32_MIN, INT32_MAX, "i32")));
    #line 32 "test/src/gc_field_lists.act"
    ((gc_field_listsQ_Fixed)(self))->d = ((uint8_t)($checked_uint_from_i64(4LL, UINT8_MAX, "u8")));
    #line 33 "test/src/gc_field_lists.act"
    ((gc_field_listsQ_Fixed)(self))->e = ((uint16_t)($checked_uint_from_i64(5LL, UINT16_MAX, "u16")));
    #line 34 "test/src/gc_field_lists.act"
    ((gc_field_listsQ_Fixed)(self))->f = ((uint32_t)($checked_uint_from_i64(6LL, UINT32_MAX, "u32")));
    #line 35 "test/src/gc_field_lists.act"
    ((gc_field_listsQ_Fixed)(self))->g = ((uint64_t)($checked_uint_from_i64(7LL, UINT64_MAX, "u64")));
    #line 36 "test/src/gc_field_lists.act"
    ((gc_field_listsQ_Fixed)(self))->h = ((uint8_t)($checked_uint_from_i64(1LL, 1, "u1")));
    #line 37 "test/src/gc_field_lists.act"
    ((gc_field_listsQ_Fixed)(self))->s = s;
    return B_None;
}
void gc_field_listsQ_FixedD___serialize__ (gc_field_listsQ_Fixed self, $Serial$state state) {
    $val_serialize(I8_ID, &self->a, state);
    $val_serialize(I16_ID, &self->b, state);
    $val_serialize(I32_ID, &self->c, state);
    $val_serialize(U8_ID, &self->d, state);
    $val_serialize(U16_ID, &self->e, state);
    $val_serialize(U32_ID, &self->f, state);
    $val_serialize(U64_ID, &self->g, state);
    $val_serialize(U1_ID, &self->h, state);
    $step_serialize(self->s, state);
}
gc_field_listsQ_Fixed gc_field_listsQ_FixedD___deserialize__ (gc_field_listsQ_Fixed self, $Serial$state state) {
    $WORD $tmp;
    if (!self) {
        self = acton_new(sizeof(struct gc_field_listsQ_Fixed), &gc_field_listsQ_FixedG_methods, gc_field_listsQ_FixedG_GCKIND);
        if (!state) {
            return self;
        }
        $DREGISTER(self, state);
    }
    $tmp = $val_deserialize(state);
    memcpy(&self->a, &$tmp, sizeof(self->a));
    $tmp = $val_deserialize(state);
    memcpy(&self->b, &$tmp, sizeof(self->b));
    $tmp = $val_deserialize(state);
    memcpy(&self->c, &$tmp, sizeof(self->c));
    $tmp = $val_deserialize(state);
    memcpy(&self->d, &$tmp, sizeof(self->d));
    $tmp = $val_deserialize(state);
    memcpy(&self->e, &$tmp, sizeof(self->e));
    $tmp = $val_deserialize(state);
    memcpy(&self->f, &$tmp, sizeof(self->f));
    $tmp = $val_deserialize(state);
    memcpy(&self->g, &$tmp, sizeof(self->g));
    $tmp = $val_deserialize(state);
    memcpy(&self->h, &$tmp, sizeof(self->h));
    ACTON_STORE_ATTR(self, s, $step_deserialize(state));
    return self;
}
gc_field_listsQ_Fixed gc_field_listsQ_FixedG_new(B_str G_1) {
    gc_field_listsQ_Fixed $tmp = acton_new(sizeof(struct gc_field_listsQ_Fixed), &gc_field_listsQ_FixedG_methods, gc_field_listsQ_FixedG_GCKIND);
    gc_field_listsQ_FixedG_methods.G_init($tmp);
    gc_field_listsQ_FixedG_methods.__init__($tmp, G_1);
    return $tmp;
}
struct gc_field_listsQ_FixedG_class gc_field_listsQ_FixedG_methods;
B_value gc_field_listsQ_OptionalsD___get_attr__ (gc_field_listsQ_Optionals self, B_str name) {
    if (name->nbytes == sizeof("oi") - 1 && memcmp(name->str, "oi", sizeof("oi") - 1) == 0) {
        return (B_value)gc_field_listsQ_OptionalsG_optional_box_oi(self);
    }
    if (name->nbytes == sizeof("of") - 1 && memcmp(name->str, "of", sizeof("of") - 1) == 0) {
        return (B_value)gc_field_listsQ_OptionalsG_optional_box_of(self);
    }
    if (name->nbytes == sizeof("ob") - 1 && memcmp(name->str, "ob", sizeof("ob") - 1) == 0) {
        return (B_value)gc_field_listsQ_OptionalsG_optional_box_ob(self);
    }
    if (name->nbytes == sizeof("o8") - 1 && memcmp(name->str, "o8", sizeof("o8") - 1) == 0) {
        return (B_value)gc_field_listsQ_OptionalsG_optional_box_o8(self);
    }
    if (name->nbytes == sizeof("s") - 1 && memcmp(name->str, "s", sizeof("s") - 1) == 0) {
        return (B_value)(self->s);
    }
    if (name->nbytes == sizeof("ol") - 1 && memcmp(name->str, "ol", sizeof("ol") - 1) == 0) {
        return (B_value)(self->ol);
    }
    return B_None;
}
B_NoneType gc_field_listsQ_OptionalsG_init (gc_field_listsQ_Optionals self) {
    return B_None;
}
#line 47 "test/src/gc_field_lists.act"
B_NoneType gc_field_listsQ_OptionalsD___init__ (gc_field_listsQ_Optionals self, B_str s) {
    #line 48 "test/src/gc_field_lists.act"
    gc_field_listsQ_OptionalsG_optional_set_oi(((gc_field_listsQ_Optionals)(self)), B_optional_int_some(1LL));
    #line 49 "test/src/gc_field_lists.act"
    gc_field_listsQ_OptionalsG_optional_set_of(((gc_field_listsQ_Optionals)(self)), B_optional_float_none());
    #line 50 "test/src/gc_field_lists.act"
    gc_field_listsQ_OptionalsG_optional_set_ob(((gc_field_listsQ_Optionals)(self)), B_optional_bool_some(true));
    #line 51 "test/src/gc_field_lists.act"
    gc_field_listsQ_OptionalsG_optional_set_o8(((gc_field_listsQ_Optionals)(self)), B_optional_u8_some(((uint8_t)($checked_uint_from_i64(4LL, UINT8_MAX, "u8")))));
    #line 52 "test/src/gc_field_lists.act"
    ((gc_field_listsQ_Optionals)(self))->s = s;
    #line 53 "test/src/gc_field_lists.act"
    ((gc_field_listsQ_Optionals)(self))->ol = B_None;
    return B_None;
}
void gc_field_listsQ_OptionalsD___serialize__ (gc_field_listsQ_Optionals self, $Serial$state state) {
    $step_serialize(gc_field_listsQ_OptionalsG_optional_box_oi(self), state);
    $step_serialize(gc_field_listsQ_OptionalsG_optional_box_of(self), state);
    $step_serialize(gc_field_listsQ_OptionalsG_optional_box_ob(self), state);
    $step_serialize(gc_field_listsQ_OptionalsG_optional_box_o8(self), state);
    $step_serialize(self->s, state);
    $step_serialize(self->ol, state);
}
gc_field_listsQ_Optionals gc_field_listsQ_OptionalsD___deserialize__ (gc_field_listsQ_Optionals self, $Serial$state state) {
    $WORD $tmp;
    if (!self) {
        self = acton_new(sizeof(struct gc_field_listsQ_Optionals), &gc_field_listsQ_OptionalsG_methods, gc_field_listsQ_OptionalsG_GCKIND);
        gc_field_listsQ_OptionalsG_optional_init(self);
        if (!state) {
            return self;
        }
        $DREGISTER(self, state);
    }
    gc_field_listsQ_OptionalsG_optional_set_oi(self, B_optional_int_from_box($step_deserialize(state)));
    gc_field_listsQ_OptionalsG_optional_set_of(self, B_optional_float_from_box($step_deserialize(state)));
    gc_field_listsQ_OptionalsG_optional_set_ob(self, B_optional_bool_from_box($step_deserialize(state)));
    gc_field_listsQ_OptionalsG_optional_set_o8(self, B_optional_u8_from_box($step_deserialize(state)));
    ACTON_STORE_ATTR(self, s, $step_deserialize(state));
    ACTON_STORE_ATTR(self, ol, $step_deserialize(state));
    return self;
}
gc_field_listsQ_Optionals gc_field_listsQ_OptionalsG_new(B_str G_1) {
    gc_field_listsQ_Optionals $tmp = acton_new(sizeof(struct gc_field_listsQ_Optionals), &gc_field_listsQ_OptionalsG_methods, gc_field_listsQ_OptionalsG_GCKIND);
    gc_field_listsQ_OptionalsG_optional_init($tmp);
    gc_field_listsQ_OptionalsG_methods.G_init($tmp);
    gc_field_listsQ_OptionalsG_methods.__init__($tmp, G_1);
    return $tmp;
}
struct gc_field_listsQ_OptionalsG_class gc_field_listsQ_OptionalsG_methods;
B_value gc_field_listsQ_PointD___get_attr__ (gc_field_listsQ_Point self, B_str name) {
    if (name->nbytes == sizeof("x") - 1 && memcmp(name->str, "x", sizeof("x") - 1) == 0) {
        return (B_value)toB_int(self->x);
    }
    if (name->nbytes == sizeof("y") - 1 && memcmp(name->str, "y", sizeof("y") - 1) == 0) {
        return (B_value)toB_float(self->y);
    }
    return B_None;
}
B_NoneType gc_field_listsQ_PointG_init (gc_field_listsQ_Point self) {
    return B_None;
}
#line 59 "test/src/gc_field_lists.act"
B_NoneType gc_field_listsQ_PointD___init__ (gc_field_listsQ_Point self, int64_t x) {
    #line 60 "test/src/gc_field_lists.act"
    ((gc_field_listsQ_Point)(self))->x = x;
    #line 61 "test/src/gc_field_lists.act"
    ((gc_field_listsQ_Point)(self))->y = 1.5;
    return B_None;
}
void gc_field_listsQ_PointD___serialize__ (gc_field_listsQ_Point self, $Serial$state state) {
    $val_serialize(I64_ID, &self->x, state);
    $val_serialize(FLOAT_ID, &self->y, state);
}
gc_field_listsQ_Point gc_field_listsQ_PointD___deserialize__ (gc_field_listsQ_Point self, $Serial$state state) {
    $WORD $tmp;
    if (!self) {
        self = acton_new(sizeof(struct gc_field_listsQ_Point), &gc_field_listsQ_PointG_methods, gc_field_listsQ_PointG_GCKIND);
        if (!state) {
            return self;
        }
        $DREGISTER(self, state);
    }
    $tmp = $val_deserialize(state);
    memcpy(&self->x, &$tmp, sizeof(self->x));
    $tmp = $val_deserialize(state);
    memcpy(&self->y, &$tmp, sizeof(self->y));
    return self;
}
gc_field_listsQ_Point gc_field_listsQ_PointG_new(int64_t G_1) {
    gc_field_listsQ_Point $tmp = acton_new(sizeof(struct gc_field_listsQ_Point), &gc_field_listsQ_PointG_methods, gc_field_listsQ_PointG_GCKIND);
    gc_field_listsQ_PointG_methods.G_init($tmp);
    gc_field_listsQ_PointG_methods.__init__($tmp, G_1);
    return $tmp;
}
struct gc_field_listsQ_PointG_class gc_field_listsQ_PointG_methods;
B_value gc_field_listsQ_HolderD___get_attr__ (gc_field_listsQ_Holder self, B_str name) {
    if (name->nbytes == sizeof("item") - 1 && memcmp(name->str, "item", sizeof("item") - 1) == 0) {
        return (B_value)(self->item);
    }
    if (name->nbytes == sizeof("count") - 1 && memcmp(name->str, "count", sizeof("count") - 1) == 0) {
        return (B_value)toB_int(self->count);
    }
    return B_None;
}
B_NoneType gc_field_listsQ_HolderG_init (gc_field_listsQ_Holder self) {
    return B_None;
}
#line 67 "test/src/gc_field_lists.act"
B_NoneType gc_field_listsQ_HolderD___init__ (gc_field_listsQ_Holder self, $WORD item) {
    #line 68 "test/src/gc_field_lists.act"
    ((gc_field_listsQ_Holder)(self))->item = item;
    #line 69 "test/src/gc_field_lists.act"
    ((gc_field_listsQ_Holder)(self))->count = 1LL;
    return B_None;
}
void gc_field_listsQ_HolderD___serialize__ (gc_field_listsQ_Holder self, $Serial$state state) {
    $step_serialize(self->item, state);
    $val_serialize(I64_ID, &self->count, state);
}
gc_field_listsQ_Holder gc_field_listsQ_HolderD___deserialize__ (gc_field_listsQ_Holder self, $Serial$state state) {
    $WORD $tmp;
    if (!self) {
        self = acton_new(sizeof(struct gc_field_listsQ_Holder), &gc_field_listsQ_HolderG_methods, gc_field_listsQ_HolderG_GCKIND);
        gc_field_listsQ_HolderG_optional_init(self);
        if (!state) {
            return self;
        }
        $DREGISTER(self, state);
    }
    ACTON_STORE_ATTR(self, item, $step_deserialize(state));
    $tmp = $val_deserialize(state);
    memcpy(&self->count, &$tmp, sizeof(self->count));
    return self;
}
gc_field_listsQ_Holder gc_field_listsQ_HolderG_new($WORD G_1) {
    gc_field_listsQ_Holder $tmp = acton_new(sizeof(struct gc_field_listsQ_Holder), &gc_field_listsQ_HolderG_methods, gc_field_listsQ_HolderG_GCKIND);
    gc_field_listsQ_HolderG_optional_init($tmp);
    gc_field_listsQ_HolderG_methods.G_init($tmp);
    gc_field_listsQ_HolderG_methods.__init__($tmp, G_1);
    return $tmp;
}
struct gc_field_listsQ_HolderG_class gc_field_listsQ_HolderG_methods;
B_value gc_field_listsQ_IntHolderD___get_attr__ (gc_field_listsQ_IntHolder self, B_str name) {
    if (name->nbytes == sizeof("item") - 1 && memcmp(name->str, "item", sizeof("item") - 1) == 0) {
        return (B_value)(self->item);
    }
    if (name->nbytes == sizeof("count") - 1 && memcmp(name->str, "count", sizeof("count") - 1) == 0) {
        return (B_value)toB_int(self->count);
    }
    if (name->nbytes == sizeof("extra") - 1 && memcmp(name->str, "extra", sizeof("extra") - 1) == 0) {
        return (B_value)toB_int(self->extra);
    }
    if (name->nbytes == sizeof("name") - 1 && memcmp(name->str, "name", sizeof("name") - 1) == 0) {
        return (B_value)(self->name);
    }
    return B_None;
}
B_NoneType gc_field_listsQ_IntHolderG_init (gc_field_listsQ_IntHolder self) {
    ((B_NoneType (*) (gc_field_listsQ_Holder))gc_field_listsQ_HolderG_methods.G_init)(((gc_field_listsQ_Holder)self));
    return B_None;
}
#line 75 "test/src/gc_field_lists.act"
B_NoneType gc_field_listsQ_IntHolderD___init__ (gc_field_listsQ_IntHolder self, int64_t item, B_str name) {
    #line 76 "test/src/gc_field_lists.act"
    ((B_NoneType (*) (gc_field_listsQ_Holder, B_int))gc_field_listsQ_HolderG_methods.__init__)(((gc_field_listsQ_Holder)self), toB_int(item));
    #line 77 "test/src/gc_field_lists.act"
    ((gc_field_listsQ_IntHolder)(self))->extra = 2LL;
    #line 78 "test/src/gc_field_lists.act"
    ((gc_field_listsQ_IntHolder)(self))->name = name;
    return B_None;
}
void gc_field_listsQ_IntHolderD___serialize__ (gc_field_listsQ_IntHolder self, $Serial$state state) {
    $step_serialize(self->item, state);
    $val_serialize(I64_ID, &self->count, state);
    $val_serialize(I64_ID, &self->extra, state);
    $step_serialize(self->name, state);
}
gc_field_listsQ_IntHolder gc_field_listsQ_IntHolderD___deserialize__ (gc_field_listsQ_IntHolder self, $Serial$state state) {
    $WORD $tmp;
    if (!self) {
        self = acton_new(sizeof(struct gc_field_listsQ_IntHolder), &gc_field_listsQ_IntHolderG_methods, gc_field_listsQ_IntHolderG_GCKIND);
        gc_field_listsQ_IntHolderG_optional_init(self);
        if (!state) {
            return self;
        }
        $DREGISTER(self, state);
    }
    ACTON_STORE_ATTR(self, item, $step_deserialize(state));
    $tmp = $val_deserialize(state);
    memcpy(&self->count, &$tmp, sizeof(self->count));
    $tmp = $val_deserialize(state);
    memcpy(&self->extra, &$tmp, sizeof(self->extra));
    ACTON_STORE_ATTR(self, name, $step_deserialize(state));
    return self;
}
gc_field_listsQ_IntHolder gc_field_listsQ_IntHolderG_new(int64_t G_1, B_str G_2) {
    gc_field_listsQ_IntHolder $tmp = acton_new(sizeof(struct gc_field_listsQ_IntHolder), &gc_field_listsQ_IntHolderG_methods, gc_field_listsQ_IntHolderG_GCKIND);
    gc_field_listsQ_IntHolderG_optional_init($tmp);
    gc_field_listsQ_IntHolderG_methods.G_init($tmp);
    gc_field_listsQ_IntHolderG_methods.__init__($tmp, G_1, G_2);
    return $tmp;
}
struct gc_field_listsQ_IntHolderG_class gc_field_listsQ_IntHolderG_methods;
#line 83 "test/src/gc_field_lists.act"
static B_NoneType gc_field_listsQ_OptHolderD___init___optional (gc_field_listsQ_OptHolder self, B_OptionalInt item) {
    #line 84 "test/src/gc_field_lists.act"
    ((B_NoneType (*) (gc_field_listsQ_Holder, B_int))gc_field_listsQ_HolderG_methods.__init__)(((gc_field_listsQ_Holder)self), B_optional_int_box(item));
    #line 85 "test/src/gc_field_lists.act"
    gc_field_listsQ_OptHolderG_optional_set_o(((gc_field_listsQ_OptHolder)(self)), item);
    return B_None;
}
B_value gc_field_listsQ_OptHolderD___get_attr__ (gc_field_listsQ_OptHolder self, B_str name) {
    if (name->nbytes == sizeof("item") - 1 && memcmp(name->str, "item", sizeof("item") - 1) == 0) {
        return (B_value)(self->item);
    }
    if (name->nbytes == sizeof("count") - 1 && memcmp(name->str, "count", sizeof("count") - 1) == 0) {
        return (B_value)toB_int(self->count);
    }
    if (name->nbytes == sizeof("o") - 1 && memcmp(name->str, "o", sizeof("o") - 1) == 0) {
        return (B_value)gc_field_listsQ_OptHolderG_optional_box_o(self);
    }
    return B_None;
}
B_NoneType gc_field_listsQ_OptHolderG_init (gc_field_listsQ_OptHolder self) {
    ((B_NoneType (*) (gc_field_listsQ_Holder))gc_field_listsQ_HolderG_methods.G_init)(((gc_field_listsQ_Holder)self));
    return B_None;
}
B_NoneType gc_field_listsQ_OptHolderD___init__ (gc_field_listsQ_OptHolder self, B_int item) {
    return gc_field_listsQ_OptHolderD___init___optional(self, B_optional_int_from_box(item));
}
void gc_field_listsQ_OptHolderD___serialize__ (gc_field_listsQ_OptHolder self, $Serial$state state) {
    $step_serialize(self->item, state);
    $val_serialize(I64_ID, &self->count, state);
    $step_serialize(gc_field_listsQ_OptHolderG_optional_box_o(self), state);
}
gc_field_listsQ_OptHolder gc_field_listsQ_OptHolderD___deserialize__ (gc_field_listsQ_OptHolder self, $Serial$state state) {
    $WORD $tmp;
    if (!self) {
        self = acton_new(sizeof(struct gc_field_listsQ_OptHolder), &gc_field_listsQ_OptHolderG_methods, gc_field_listsQ_OptHolderG_GCKIND);
        gc_field_listsQ_OptHolderG_optional_init(self);
        if (!state) {
            return self;
        }
        $DREGISTER(self, state);
    }
    ACTON_STORE_ATTR(self, item, $step_deserialize(state));
    $tmp = $val_deserialize(state);
    memcpy(&self->count, &$tmp, sizeof(self->count));
    gc_field_listsQ_OptHolderG_optional_set_o(self, B_optional_int_from_box($step_deserialize(state)));
    return self;
}
gc_field_listsQ_OptHolder gc_field_listsQ_OptHolderG_new(B_int G_1) {
    gc_field_listsQ_OptHolder $tmp = acton_new(sizeof(struct gc_field_listsQ_OptHolder), &gc_field_listsQ_OptHolderG_methods, gc_field_listsQ_OptHolderG_GCKIND);
    gc_field_listsQ_OptHolderG_optional_init($tmp);
    gc_field_listsQ_OptHolderG_methods.G_init($tmp);
    gc_field_listsQ_OptHolderG_methods.__init__($tmp, G_1);
    return $tmp;
}
gc_field_listsQ_OptHolder gc_field_listsQ_OptHolderG_new_optional(B_OptionalInt G_1) {
    gc_field_listsQ_OptHolder $tmp = acton_new(sizeof(struct gc_field_listsQ_OptHolder), &gc_field_listsQ_OptHolderG_methods, gc_field_listsQ_OptHolderG_GCKIND);
    gc_field_listsQ_OptHolderG_optional_init($tmp);
    gc_field_listsQ_OptHolderG_methods.G_init($tmp);
    gc_field_listsQ_OptHolderD___init___optional($tmp, G_1);
    return $tmp;
}
struct gc_field_listsQ_OptHolderG_class gc_field_listsQ_OptHolderG_methods;
B_value gc_field_listsQ_PairD___get_attr__ (gc_field_listsQ_Pair self, B_str name) {
    if (name->nbytes == sizeof("a") - 1 && memcmp(name->str, "a", sizeof("a") - 1) == 0) {
        return (B_value)(self->a);
    }
    if (name->nbytes == sizeof("b") - 1 && memcmp(name->str, "b", sizeof("b") - 1) == 0) {
        return (B_value)(self->b);
    }
    return B_None;
}
B_NoneType gc_field_listsQ_PairG_init (gc_field_listsQ_Pair self) {
    return B_None;
}
#line 91 "test/src/gc_field_lists.act"
B_NoneType gc_field_listsQ_PairD___init__ (gc_field_listsQ_Pair self, $WORD a, $WORD b) {
    #line 92 "test/src/gc_field_lists.act"
    ((gc_field_listsQ_Pair)(self))->a = a;
    #line 93 "test/src/gc_field_lists.act"
    ((gc_field_listsQ_Pair)(self))->b = b;
    return B_None;
}
void gc_field_listsQ_PairD___serialize__ (gc_field_listsQ_Pair self, $Serial$state state) {
    $step_serialize(self->a, state);
    $step_serialize(self->b, state);
}
gc_field_listsQ_Pair gc_field_listsQ_PairD___deserialize__ (gc_field_listsQ_Pair self, $Serial$state state) {
    $WORD $tmp;
    if (!self) {
        self = acton_new(sizeof(struct gc_field_listsQ_Pair), &gc_field_listsQ_PairG_methods, gc_field_listsQ_PairG_GCKIND);
        gc_field_listsQ_PairG_optional_init(self);
        if (!state) {
            return self;
        }
        $DREGISTER(self, state);
    }
    ACTON_STORE_ATTR(self, a, $step_deserialize(state));
    ACTON_STORE_ATTR(self, b, $step_deserialize(state));
    return self;
}
gc_field_listsQ_Pair gc_field_listsQ_PairG_new($WORD G_1, $WORD G_2) {
    gc_field_listsQ_Pair $tmp = acton_new(sizeof(struct gc_field_listsQ_Pair), &gc_field_listsQ_PairG_methods, gc_field_listsQ_PairG_GCKIND);
    gc_field_listsQ_PairG_optional_init($tmp);
    gc_field_listsQ_PairG_methods.G_init($tmp);
    gc_field_listsQ_PairG_methods.__init__($tmp, G_1, G_2);
    return $tmp;
}
struct gc_field_listsQ_PairG_class gc_field_listsQ_PairG_methods;
B_value gc_field_listsQ_FlagsD___get_attr__ (gc_field_listsQ_Flags self, B_str name) {
    if (name->nbytes == sizeof("a") - 1 && memcmp(name->str, "a", sizeof("a") - 1) == 0) {
        return (B_value)(self->a);
    }
    if (name->nbytes == sizeof("b") - 1 && memcmp(name->str, "b", sizeof("b") - 1) == 0) {
        return (B_value)(self->b);
    }
    return B_None;
}
B_NoneType gc_field_listsQ_FlagsG_init (gc_field_listsQ_Flags self) {
    ((B_NoneType (*) (gc_field_listsQ_Pair))gc_field_listsQ_PairG_methods.G_init)(((gc_field_listsQ_Pair)self));
    return B_None;
}
#line 96 "test/src/gc_field_lists.act"
B_NoneType gc_field_listsQ_FlagsD___init__ (gc_field_listsQ_Flags self) {
    #line 97 "test/src/gc_field_lists.act"
    ((B_NoneType (*) (gc_field_listsQ_Pair, B_bool, B_bool))gc_field_listsQ_PairG_methods.__init__)(((gc_field_listsQ_Pair)self), B_True, B_False);
    return B_None;
}
void gc_field_listsQ_FlagsD___serialize__ (gc_field_listsQ_Flags self, $Serial$state state) {
    $step_serialize(self->a, state);
    $step_serialize(self->b, state);
}
gc_field_listsQ_Flags gc_field_listsQ_FlagsD___deserialize__ (gc_field_listsQ_Flags self, $Serial$state state) {
    $WORD $tmp;
    if (!self) {
        self = acton_new(sizeof(struct gc_field_listsQ_Flags), &gc_field_listsQ_FlagsG_methods, gc_field_listsQ_FlagsG_GCKIND);
        gc_field_listsQ_FlagsG_optional_init(self);
        if (!state) {
            return self;
        }
        $DREGISTER(self, state);
    }
    ACTON_STORE_ATTR(self, a, $step_deserialize(state));
    ACTON_STORE_ATTR(self, b, $step_deserialize(state));
    return self;
}
gc_field_listsQ_Flags gc_field_listsQ_FlagsG_new() {
    gc_field_listsQ_Flags $tmp = acton_new(sizeof(struct gc_field_listsQ_Flags), &gc_field_listsQ_FlagsG_methods, gc_field_listsQ_FlagsG_GCKIND);
    gc_field_listsQ_FlagsG_optional_init($tmp);
    gc_field_listsQ_FlagsG_methods.G_init($tmp);
    gc_field_listsQ_FlagsG_methods.__init__($tmp);
    return $tmp;
}
struct gc_field_listsQ_FlagsG_class gc_field_listsQ_FlagsG_methods;
B_value gc_field_listsQ_WideD___get_attr__ (gc_field_listsQ_Wide self, B_str name) {
    if (name->nbytes == sizeof("f0") - 1 && memcmp(name->str, "f0", sizeof("f0") - 1) == 0) {
        return (B_value)toB_int(self->f0);
    }
    if (name->nbytes == sizeof("f1") - 1 && memcmp(name->str, "f1", sizeof("f1") - 1) == 0) {
        return (B_value)(self->f1);
    }
    if (name->nbytes == sizeof("f2") - 1 && memcmp(name->str, "f2", sizeof("f2") - 1) == 0) {
        return (B_value)toB_int(self->f2);
    }
    if (name->nbytes == sizeof("f3") - 1 && memcmp(name->str, "f3", sizeof("f3") - 1) == 0) {
        return (B_value)(self->f3);
    }
    if (name->nbytes == sizeof("f4") - 1 && memcmp(name->str, "f4", sizeof("f4") - 1) == 0) {
        return (B_value)toB_int(self->f4);
    }
    if (name->nbytes == sizeof("f5") - 1 && memcmp(name->str, "f5", sizeof("f5") - 1) == 0) {
        return (B_value)(self->f5);
    }
    if (name->nbytes == sizeof("f6") - 1 && memcmp(name->str, "f6", sizeof("f6") - 1) == 0) {
        return (B_value)toB_int(self->f6);
    }
    if (name->nbytes == sizeof("f7") - 1 && memcmp(name->str, "f7", sizeof("f7") - 1) == 0) {
        return (B_value)(self->f7);
    }
    if (name->nbytes == sizeof("f8") - 1 && memcmp(name->str, "f8", sizeof("f8") - 1) == 0) {
        return (B_value)toB_int(self->f8);
    }
    if (name->nbytes == sizeof("f9") - 1 && memcmp(name->str, "f9", sizeof("f9") - 1) == 0) {
        return (B_value)(self->f9);
    }
    if (name->nbytes == sizeof("f10") - 1 && memcmp(name->str, "f10", sizeof("f10") - 1) == 0) {
        return (B_value)toB_int(self->f10);
    }
    if (name->nbytes == sizeof("f11") - 1 && memcmp(name->str, "f11", sizeof("f11") - 1) == 0) {
        return (B_value)(self->f11);
    }
    if (name->nbytes == sizeof("f12") - 1 && memcmp(name->str, "f12", sizeof("f12") - 1) == 0) {
        return (B_value)toB_int(self->f12);
    }
    if (name->nbytes == sizeof("f13") - 1 && memcmp(name->str, "f13", sizeof("f13") - 1) == 0) {
        return (B_value)(self->f13);
    }
    if (name->nbytes == sizeof("f14") - 1 && memcmp(name->str, "f14", sizeof("f14") - 1) == 0) {
        return (B_value)toB_int(self->f14);
    }
    if (name->nbytes == sizeof("f15") - 1 && memcmp(name->str, "f15", sizeof("f15") - 1) == 0) {
        return (B_value)(self->f15);
    }
    if (name->nbytes == sizeof("f16") - 1 && memcmp(name->str, "f16", sizeof("f16") - 1) == 0) {
        return (B_value)toB_int(self->f16);
    }
    if (name->nbytes == sizeof("f17") - 1 && memcmp(name->str, "f17", sizeof("f17") - 1) == 0) {
        return (B_value)(self->f17);
    }
    if (name->nbytes == sizeof("f18") - 1 && memcmp(name->str, "f18", sizeof("f18") - 1) == 0) {
        return (B_value)toB_int(self->f18);
    }
    if (name->nbytes == sizeof("f19") - 1 && memcmp(name->str, "f19", sizeof("f19") - 1) == 0) {
        return (B_value)(self->f19);
    }
    if (name->nbytes == sizeof("f20") - 1 && memcmp(name->str, "f20", sizeof("f20") - 1) == 0) {
        return (B_value)toB_int(self->f20);
    }
    if (name->nbytes == sizeof("f21") - 1 && memcmp(name->str, "f21", sizeof("f21") - 1) == 0) {
        return (B_value)(self->f21);
    }
    if (name->nbytes == sizeof("f22") - 1 && memcmp(name->str, "f22", sizeof("f22") - 1) == 0) {
        return (B_value)toB_int(self->f22);
    }
    if (name->nbytes == sizeof("f23") - 1 && memcmp(name->str, "f23", sizeof("f23") - 1) == 0) {
        return (B_value)(self->f23);
    }
    if (name->nbytes == sizeof("f24") - 1 && memcmp(name->str, "f24", sizeof("f24") - 1) == 0) {
        return (B_value)toB_int(self->f24);
    }
    if (name->nbytes == sizeof("f25") - 1 && memcmp(name->str, "f25", sizeof("f25") - 1) == 0) {
        return (B_value)(self->f25);
    }
    if (name->nbytes == sizeof("f26") - 1 && memcmp(name->str, "f26", sizeof("f26") - 1) == 0) {
        return (B_value)toB_int(self->f26);
    }
    if (name->nbytes == sizeof("f27") - 1 && memcmp(name->str, "f27", sizeof("f27") - 1) == 0) {
        return (B_value)(self->f27);
    }
    if (name->nbytes == sizeof("f28") - 1 && memcmp(name->str, "f28", sizeof("f28") - 1) == 0) {
        return (B_value)toB_int(self->f28);
    }
    if (name->nbytes == sizeof("f29") - 1 && memcmp(name->str, "f29", sizeof("f29") - 1) == 0) {
        return (B_value)(self->f29);
    }
    if (name->nbytes == sizeof("f30") - 1 && memcmp(name->str, "f30", sizeof("f30") - 1) == 0) {
        return (B_value)toB_int(self->f30);
    }
    if (name->nbytes == sizeof("f31") - 1 && memcmp(name->str, "f31", sizeof("f31") - 1) == 0) {
        return (B_value)(self->f31);
    }
    if (name->nbytes == sizeof("f32") - 1 && memcmp(name->str, "f32", sizeof("f32") - 1) == 0) {
        return (B_value)toB_int(self->f32);
    }
    if (name->nbytes == sizeof("f33") - 1 && memcmp(name->str, "f33", sizeof("f33") - 1) == 0) {
        return (B_value)(self->f33);
    }
    if (name->nbytes == sizeof("f34") - 1 && memcmp(name->str, "f34", sizeof("f34") - 1) == 0) {
        return (B_value)toB_int(self->f34);
    }
    if (name->nbytes == sizeof("f35") - 1 && memcmp(name->str, "f35", sizeof("f35") - 1) == 0) {
        return (B_value)(self->f35);
    }
    if (name->nbytes == sizeof("f36") - 1 && memcmp(name->str, "f36", sizeof("f36") - 1) == 0) {
        return (B_value)toB_int(self->f36);
    }
    if (name->nbytes == sizeof("f37") - 1 && memcmp(name->str, "f37", sizeof("f37") - 1) == 0) {
        return (B_value)(self->f37);
    }
    if (name->nbytes == sizeof("f38") - 1 && memcmp(name->str, "f38", sizeof("f38") - 1) == 0) {
        return (B_value)toB_int(self->f38);
    }
    if (name->nbytes == sizeof("f39") - 1 && memcmp(name->str, "f39", sizeof("f39") - 1) == 0) {
        return (B_value)(self->f39);
    }
    if (name->nbytes == sizeof("f40") - 1 && memcmp(name->str, "f40", sizeof("f40") - 1) == 0) {
        return (B_value)toB_int(self->f40);
    }
    if (name->nbytes == sizeof("f41") - 1 && memcmp(name->str, "f41", sizeof("f41") - 1) == 0) {
        return (B_value)(self->f41);
    }
    if (name->nbytes == sizeof("f42") - 1 && memcmp(name->str, "f42", sizeof("f42") - 1) == 0) {
        return (B_value)toB_int(self->f42);
    }
    if (name->nbytes == sizeof("f43") - 1 && memcmp(name->str, "f43", sizeof("f43") - 1) == 0) {
        return (B_value)(self->f43);
    }
    if (name->nbytes == sizeof("f44") - 1 && memcmp(name->str, "f44", sizeof("f44") - 1) == 0) {
        return (B_value)toB_int(self->f44);
    }
    if (name->nbytes == sizeof("f45") - 1 && memcmp(name->str, "f45", sizeof("f45") - 1) == 0) {
        return (B_value)(self->f45);
    }
    if (name->nbytes == sizeof("f46") - 1 && memcmp(name->str, "f46", sizeof("f46") - 1) == 0) {
        return (B_value)toB_int(self->f46);
    }
    if (name->nbytes == sizeof("f47") - 1 && memcmp(name->str, "f47", sizeof("f47") - 1) == 0) {
        return (B_value)(self->f47);
    }
    if (name->nbytes == sizeof("f48") - 1 && memcmp(name->str, "f48", sizeof("f48") - 1) == 0) {
        return (B_value)toB_int(self->f48);
    }
    if (name->nbytes == sizeof("f49") - 1 && memcmp(name->str, "f49", sizeof("f49") - 1) == 0) {
        return (B_value)(self->f49);
    }
    if (name->nbytes == sizeof("f50") - 1 && memcmp(name->str, "f50", sizeof("f50") - 1) == 0) {
        return (B_value)toB_int(self->f50);
    }
    if (name->nbytes == sizeof("f51") - 1 && memcmp(name->str, "f51", sizeof("f51") - 1) == 0) {
        return (B_value)(self->f51);
    }
    if (name->nbytes == sizeof("f52") - 1 && memcmp(name->str, "f52", sizeof("f52") - 1) == 0) {
        return (B_value)toB_int(self->f52);
    }
    if (name->nbytes == sizeof("f53") - 1 && memcmp(name->str, "f53", sizeof("f53") - 1) == 0) {
        return (B_value)(self->f53);
    }
    if (name->nbytes == sizeof("f54") - 1 && memcmp(name->str, "f54", sizeof("f54") - 1) == 0) {
        return (B_value)toB_int(self->f54);
    }
    if (name->nbytes == sizeof("f55") - 1 && memcmp(name->str, "f55", sizeof("f55") - 1) == 0) {
        return (B_value)(self->f55);
    }
    if (name->nbytes == sizeof("f56") - 1 && memcmp(name->str, "f56", sizeof("f56") - 1) == 0) {
        return (B_value)toB_int(self->f56);
    }
    if (name->nbytes == sizeof("f57") - 1 && memcmp(name->str, "f57", sizeof("f57") - 1) == 0) {
        return (B_value)(self->f57);
    }
    if (name->nbytes == sizeof("f58") - 1 && memcmp(name->str, "f58", sizeof("f58") - 1) == 0) {
        return (B_value)toB_int(self->f58);
    }
    if (name->nbytes == sizeof("f59") - 1 && memcmp(name->str, "f59", sizeof("f59") - 1) == 0) {
        return (B_value)(self->f59);
    }
    if (name->nbytes == sizeof("f60") - 1 && memcmp(name->str, "f60", sizeof("f60") - 1) == 0) {
        return (B_value)toB_int(self->f60);
    }
    if (name->nbytes == sizeof("f61") - 1 && memcmp(name->str, "f61", sizeof("f61") - 1) == 0) {
        return (B_value)(self->f61);
    }
    if (name->nbytes == sizeof("f62") - 1 && memcmp(name->str, "f62", sizeof("f62") - 1) == 0) {
        return (B_value)toB_int(self->f62);
    }
    if (name->nbytes == sizeof("f63") - 1 && memcmp(name->str, "f63", sizeof("f63") - 1) == 0) {
        return (B_value)(self->f63);
    }
    if (name->nbytes == sizeof("f64") - 1 && memcmp(name->str, "f64", sizeof("f64") - 1) == 0) {
        return (B_value)toB_int(self->f64);
    }
    if (name->nbytes == sizeof("f65") - 1 && memcmp(name->str, "f65", sizeof("f65") - 1) == 0) {
        return (B_value)(self->f65);
    }
    if (name->nbytes == sizeof("f66") - 1 && memcmp(name->str, "f66", sizeof("f66") - 1) == 0) {
        return (B_value)toB_int(self->f66);
    }
    if (name->nbytes == sizeof("f67") - 1 && memcmp(name->str, "f67", sizeof("f67") - 1) == 0) {
        return (B_value)(self->f67);
    }
    if (name->nbytes == sizeof("f68") - 1 && memcmp(name->str, "f68", sizeof("f68") - 1) == 0) {
        return (B_value)toB_int(self->f68);
    }
    if (name->nbytes == sizeof("f69") - 1 && memcmp(name->str, "f69", sizeof("f69") - 1) == 0) {
        return (B_value)(self->f69);
    }
    return B_None;
}
B_NoneType gc_field_listsQ_WideG_init (gc_field_listsQ_Wide self) {
    return B_None;
}
#line 171 "test/src/gc_field_lists.act"
B_NoneType gc_field_listsQ_WideD___init__ (gc_field_listsQ_Wide self, int64_t n, B_str s) {
    #line 172 "test/src/gc_field_lists.act"
    ((gc_field_listsQ_Wide)(self))->f0 = n;
    #line 173 "test/src/gc_field_lists.act"
    ((gc_field_listsQ_Wide)(self))->f1 = s;
    #line 174 "test/src/gc_field_lists.act"
    ((gc_field_listsQ_Wide)(self))->f2 = n;
    #line 175 "test/src/gc_field_lists.act"
    ((gc_field_listsQ_Wide)(self))->f3 = s;
    #line 176 "test/src/gc_field_lists.act"
    ((gc_field_listsQ_Wide)(self))->f4 = n;
    #line 177 "test/src/gc_field_lists.act"
    ((gc_field_listsQ_Wide)(self))->f5 = s;
    #line 178 "test/src/gc_field_lists.act"
    ((gc_field_listsQ_Wide)(self))->f6 = n;
    #line 179 "test/src/gc_field_lists.act"
    ((gc_field_listsQ_Wide)(self))->f7 = s;
    #line 180 "test/src/gc_field_lists.act"
    ((gc_field_listsQ_Wide)(self))->f8 = n;
    #line 181 "test/src/gc_field_lists.act"
    ((gc_field_listsQ_Wide)(self))->f9 = s;
    #line 182 "test/src/gc_field_lists.act"
    ((gc_field_listsQ_Wide)(self))->f10 = n;
    #line 183 "test/src/gc_field_lists.act"
    ((gc_field_listsQ_Wide)(self))->f11 = s;
    #line 184 "test/src/gc_field_lists.act"
    ((gc_field_listsQ_Wide)(self))->f12 = n;
    #line 185 "test/src/gc_field_lists.act"
    ((gc_field_listsQ_Wide)(self))->f13 = s;
    #line 186 "test/src/gc_field_lists.act"
    ((gc_field_listsQ_Wide)(self))->f14 = n;
    #line 187 "test/src/gc_field_lists.act"
    ((gc_field_listsQ_Wide)(self))->f15 = s;
    #line 188 "test/src/gc_field_lists.act"
    ((gc_field_listsQ_Wide)(self))->f16 = n;
    #line 189 "test/src/gc_field_lists.act"
    ((gc_field_listsQ_Wide)(self))->f17 = s;
    #line 190 "test/src/gc_field_lists.act"
    ((gc_field_listsQ_Wide)(self))->f18 = n;
    #line 191 "test/src/gc_field_lists.act"
    ((gc_field_listsQ_Wide)(self))->f19 = s;
    #line 192 "test/src/gc_field_lists.act"
    ((gc_field_listsQ_Wide)(self))->f20 = n;
    #line 193 "test/src/gc_field_lists.act"
    ((gc_field_listsQ_Wide)(self))->f21 = s;
    #line 194 "test/src/gc_field_lists.act"
    ((gc_field_listsQ_Wide)(self))->f22 = n;
    #line 195 "test/src/gc_field_lists.act"
    ((gc_field_listsQ_Wide)(self))->f23 = s;
    #line 196 "test/src/gc_field_lists.act"
    ((gc_field_listsQ_Wide)(self))->f24 = n;
    #line 197 "test/src/gc_field_lists.act"
    ((gc_field_listsQ_Wide)(self))->f25 = s;
    #line 198 "test/src/gc_field_lists.act"
    ((gc_field_listsQ_Wide)(self))->f26 = n;
    #line 199 "test/src/gc_field_lists.act"
    ((gc_field_listsQ_Wide)(self))->f27 = s;
    #line 200 "test/src/gc_field_lists.act"
    ((gc_field_listsQ_Wide)(self))->f28 = n;
    #line 201 "test/src/gc_field_lists.act"
    ((gc_field_listsQ_Wide)(self))->f29 = s;
    #line 202 "test/src/gc_field_lists.act"
    ((gc_field_listsQ_Wide)(self))->f30 = n;
    #line 203 "test/src/gc_field_lists.act"
    ((gc_field_listsQ_Wide)(self))->f31 = s;
    #line 204 "test/src/gc_field_lists.act"
    ((gc_field_listsQ_Wide)(self))->f32 = n;
    #line 205 "test/src/gc_field_lists.act"
    ((gc_field_listsQ_Wide)(self))->f33 = s;
    #line 206 "test/src/gc_field_lists.act"
    ((gc_field_listsQ_Wide)(self))->f34 = n;
    #line 207 "test/src/gc_field_lists.act"
    ((gc_field_listsQ_Wide)(self))->f35 = s;
    #line 208 "test/src/gc_field_lists.act"
    ((gc_field_listsQ_Wide)(self))->f36 = n;
    #line 209 "test/src/gc_field_lists.act"
    ((gc_field_listsQ_Wide)(self))->f37 = s;
    #line 210 "test/src/gc_field_lists.act"
    ((gc_field_listsQ_Wide)(self))->f38 = n;
    #line 211 "test/src/gc_field_lists.act"
    ((gc_field_listsQ_Wide)(self))->f39 = s;
    #line 212 "test/src/gc_field_lists.act"
    ((gc_field_listsQ_Wide)(self))->f40 = n;
    #line 213 "test/src/gc_field_lists.act"
    ((gc_field_listsQ_Wide)(self))->f41 = s;
    #line 214 "test/src/gc_field_lists.act"
    ((gc_field_listsQ_Wide)(self))->f42 = n;
    #line 215 "test/src/gc_field_lists.act"
    ((gc_field_listsQ_Wide)(self))->f43 = s;
    #line 216 "test/src/gc_field_lists.act"
    ((gc_field_listsQ_Wide)(self))->f44 = n;
    #line 217 "test/src/gc_field_lists.act"
    ((gc_field_listsQ_Wide)(self))->f45 = s;
    #line 218 "test/src/gc_field_lists.act"
    ((gc_field_listsQ_Wide)(self))->f46 = n;
    #line 219 "test/src/gc_field_lists.act"
    ((gc_field_listsQ_Wide)(self))->f47 = s;
    #line 220 "test/src/gc_field_lists.act"
    ((gc_field_listsQ_Wide)(self))->f48 = n;
    #line 221 "test/src/gc_field_lists.act"
    ((gc_field_listsQ_Wide)(self))->f49 = s;
    #line 222 "test/src/gc_field_lists.act"
    ((gc_field_listsQ_Wide)(self))->f50 = n;
    #line 223 "test/src/gc_field_lists.act"
    ((gc_field_listsQ_Wide)(self))->f51 = s;
    #line 224 "test/src/gc_field_lists.act"
    ((gc_field_listsQ_Wide)(self))->f52 = n;
    #line 225 "test/src/gc_field_lists.act"
    ((gc_field_listsQ_Wide)(self))->f53 = s;
    #line 226 "test/src/gc_field_lists.act"
    ((gc_field_listsQ_Wide)(self))->f54 = n;
    #line 227 "test/src/gc_field_lists.act"
    ((gc_field_listsQ_Wide)(self))->f55 = s;
    #line 228 "test/src/gc_field_lists.act"
    ((gc_field_listsQ_Wide)(self))->f56 = n;
    #line 229 "test/src/gc_field_lists.act"
    ((gc_field_listsQ_Wide)(self))->f57 = s;
    #line 230 "test/src/gc_field_lists.act"
    ((gc_field_listsQ_Wide)(self))->f58 = n;
    #line 231 "test/src/gc_field_lists.act"
    ((gc_field_listsQ_Wide)(self))->f59 = s;
    #line 232 "test/src/gc_field_lists.act"
    ((gc_field_listsQ_Wide)(self))->f60 = n;
    #line 233 "test/src/gc_field_lists.act"
    ((gc_field_listsQ_Wide)(self))->f61 = s;
    #line 234 "test/src/gc_field_lists.act"
    ((gc_field_listsQ_Wide)(self))->f62 = n;
    #line 235 "test/src/gc_field_lists.act"
    ((gc_field_listsQ_Wide)(self))->f63 = s;
    #line 236 "test/src/gc_field_lists.act"
    ((gc_field_listsQ_Wide)(self))->f64 = n;
    #line 237 "test/src/gc_field_lists.act"
    ((gc_field_listsQ_Wide)(self))->f65 = s;
    #line 238 "test/src/gc_field_lists.act"
    ((gc_field_listsQ_Wide)(self))->f66 = n;
    #line 239 "test/src/gc_field_lists.act"
    ((gc_field_listsQ_Wide)(self))->f67 = s;
    #line 240 "test/src/gc_field_lists.act"
    ((gc_field_listsQ_Wide)(self))->f68 = n;
    #line 241 "test/src/gc_field_lists.act"
    ((gc_field_listsQ_Wide)(self))->f69 = s;
    return B_None;
}
void gc_field_listsQ_WideD___serialize__ (gc_field_listsQ_Wide self, $Serial$state state) {
    $val_serialize(I64_ID, &self->f0, state);
    $step_serialize(self->f1, state);
    $val_serialize(I64_ID, &self->f2, state);
    $step_serialize(self->f3, state);
    $val_serialize(I64_ID, &self->f4, state);
    $step_serialize(self->f5, state);
    $val_serialize(I64_ID, &self->f6, state);
    $step_serialize(self->f7, state);
    $val_serialize(I64_ID, &self->f8, state);
    $step_serialize(self->f9, state);
    $val_serialize(I64_ID, &self->f10, state);
    $step_serialize(self->f11, state);
    $val_serialize(I64_ID, &self->f12, state);
    $step_serialize(self->f13, state);
    $val_serialize(I64_ID, &self->f14, state);
    $step_serialize(self->f15, state);
    $val_serialize(I64_ID, &self->f16, state);
    $step_serialize(self->f17, state);
    $val_serialize(I64_ID, &self->f18, state);
    $step_serialize(self->f19, state);
    $val_serialize(I64_ID, &self->f20, state);
    $step_serialize(self->f21, state);
    $val_serialize(I64_ID, &self->f22, state);
    $step_serialize(self->f23, state);
    $val_serialize(I64_ID, &self->f24, state);
    $step_serialize(self->f25, state);
    $val_serialize(I64_ID, &self->f26, state);
    $step_serialize(self->f27, state);
    $val_serialize(I64_ID, &self->f28, state);
    $step_serialize(self->f29, state);
    $val_serialize(I64_ID, &self->f30, state);
    $step_serialize(self->f31, state);
    $val_serialize(I64_ID, &self->f32, state);
    $step_serialize(self->f33, state);
    $val_serialize(I64_ID, &self->f34, state);
    $step_serialize(self->f35, state);
    $val_serialize(I64_ID, &self->f36, state);
    $step_serialize(self->f37, state);
    $val_serialize(I64_ID, &self->f38, state);
    $step_serialize(self->f39, state);
    $val_serialize(I64_ID, &self->f40, state);
    $step_serialize(self->f41, state);
    $val_serialize(I64_ID, &self->f42, state);
    $step_serialize(self->f43, state);
    $val_serialize(I64_ID, &self->f44, state);
    $step_serialize(self->f45, state);
    $val_serialize(I64_ID, &self->f46, state);
    $step_serialize(self->f47, state);
    $val_serialize(I64_ID, &self->f48, state);
    $step_serialize(self->f49, state);
    $val_serialize(I64_ID, &self->f50, state);
    $step_serialize(self->f51, state);
    $val_serialize(I64_ID, &self->f52, state);
    $step_serialize(self->f53, state);
    $val_serialize(I64_ID, &self->f54, state);
    $step_serialize(self->f55, state);
    $val_serialize(I64_ID, &self->f56, state);
    $step_serialize(self->f57, state);
    $val_serialize(I64_ID, &self->f58, state);
    $step_serialize(self->f59, state);
    $val_serialize(I64_ID, &self->f60, state);
    $step_serialize(self->f61, state);
    $val_serialize(I64_ID, &self->f62, state);
    $step_serialize(self->f63, state);
    $val_serialize(I64_ID, &self->f64, state);
    $step_serialize(self->f65, state);
    $val_serialize(I64_ID, &self->f66, state);
    $step_serialize(self->f67, state);
    $val_serialize(I64_ID, &self->f68, state);
    $step_serialize(self->f69, state);
}
gc_field_listsQ_Wide gc_field_listsQ_WideD___deserialize__ (gc_field_listsQ_Wide self, $Serial$state state) {
    $WORD $tmp;
    if (!self) {
        self = acton_new(sizeof(struct gc_field_listsQ_Wide), &gc_field_listsQ_WideG_methods, gc_field_listsQ_WideG_GCKIND);
        if (!state) {
            return self;
        }
        $DREGISTER(self, state);
    }
    $tmp = $val_deserialize(state);
    memcpy(&self->f0, &$tmp, sizeof(self->f0));
    ACTON_STORE_ATTR(self, f1, $step_deserialize(state));
    $tmp = $val_deserialize(state);
    memcpy(&self->f2, &$tmp, sizeof(self->f2));
    ACTON_STORE_ATTR(self, f3, $step_deserialize(state));
    $tmp = $val_deserialize(state);
    memcpy(&self->f4, &$tmp, sizeof(self->f4));
    ACTON_STORE_ATTR(self, f5, $step_deserialize(state));
    $tmp = $val_deserialize(state);
    memcpy(&self->f6, &$tmp, sizeof(self->f6));
    ACTON_STORE_ATTR(self, f7, $step_deserialize(state));
    $tmp = $val_deserialize(state);
    memcpy(&self->f8, &$tmp, sizeof(self->f8));
    ACTON_STORE_ATTR(self, f9, $step_deserialize(state));
    $tmp = $val_deserialize(state);
    memcpy(&self->f10, &$tmp, sizeof(self->f10));
    ACTON_STORE_ATTR(self, f11, $step_deserialize(state));
    $tmp = $val_deserialize(state);
    memcpy(&self->f12, &$tmp, sizeof(self->f12));
    ACTON_STORE_ATTR(self, f13, $step_deserialize(state));
    $tmp = $val_deserialize(state);
    memcpy(&self->f14, &$tmp, sizeof(self->f14));
    ACTON_STORE_ATTR(self, f15, $step_deserialize(state));
    $tmp = $val_deserialize(state);
    memcpy(&self->f16, &$tmp, sizeof(self->f16));
    ACTON_STORE_ATTR(self, f17, $step_deserialize(state));
    $tmp = $val_deserialize(state);
    memcpy(&self->f18, &$tmp, sizeof(self->f18));
    ACTON_STORE_ATTR(self, f19, $step_deserialize(state));
    $tmp = $val_deserialize(state);
    memcpy(&self->f20, &$tmp, sizeof(self->f20));
    ACTON_STORE_ATTR(self, f21, $step_deserialize(state));
    $tmp = $val_deserialize(state);
    memcpy(&self->f22, &$tmp, sizeof(self->f22));
    ACTON_STORE_ATTR(self, f23, $step_deserialize(state));
    $tmp = $val_deserialize(state);
    memcpy(&self->f24, &$tmp, sizeof(self->f24));
    ACTON_STORE_ATTR(self, f25, $step_deserialize(state));
    $tmp = $val_deserialize(state);
    memcpy(&self->f26, &$tmp, sizeof(self->f26));
    ACTON_STORE_ATTR(self, f27, $step_deserialize(state));
    $tmp = $val_deserialize(state);
    memcpy(&self->f28, &$tmp, sizeof(self->f28));
    ACTON_STORE_ATTR(self, f29, $step_deserialize(state));
    $tmp = $val_deserialize(state);
    memcpy(&self->f30, &$tmp, sizeof(self->f30));
    ACTON_STORE_ATTR(self, f31, $step_deserialize(state));
    $tmp = $val_deserialize(state);
    memcpy(&self->f32, &$tmp, sizeof(self->f32));
    ACTON_STORE_ATTR(self, f33, $step_deserialize(state));
    $tmp = $val_deserialize(state);
    memcpy(&self->f34, &$tmp, sizeof(self->f34));
    ACTON_STORE_ATTR(self, f35, $step_deserialize(state));
    $tmp = $val_deserialize(state);
    memcpy(&self->f36, &$tmp, sizeof(self->f36));
    ACTON_STORE_ATTR(self, f37, $step_deserialize(state));
    $tmp = $val_deserialize(state);
    memcpy(&self->f38, &$tmp, sizeof(self->f38));
    ACTON_STORE_ATTR(self, f39, $step_deserialize(state));
    $tmp = $val_deserialize(state);
    memcpy(&self->f40, &$tmp, sizeof(self->f40));
    ACTON_STORE_ATTR(self, f41, $step_deserialize(state));
    $tmp = $val_deserialize(state);
    memcpy(&self->f42, &$tmp, sizeof(self->f42));
    ACTON_STORE_ATTR(self, f43, $step_deserialize(state));
    $tmp = $val_deserialize(state);
    memcpy(&self->f44, &$tmp, sizeof(self->f44));
    ACTON_STORE_ATTR(self, f45, $step_deserialize(state));
    $tmp = $val_deserialize(state);
    memcpy(&self->f46, &$tmp, sizeof(self->f46));
    ACTON_STORE_ATTR(self, f47, $step_deserialize(state));
    $tmp = $val_deserialize(state);
    memcpy(&self->f48, &$tmp, sizeof(self->f48));
    ACTON_STORE_ATTR(self, f49, $step_deserialize(state));
    $tmp = $val_deserialize(state);
    memcpy(&self->f50, &$tmp, sizeof(self->f50));
    ACTON_STORE_ATTR(self, f51, $step_deserialize(state));
    $tmp = $val_deserialize(state);
    memcpy(&self->f52, &$tmp, sizeof(self->f52));
    ACTON_STORE_ATTR(self, f53, $step_deserialize(state));
    $tmp = $val_deserialize(state);
    memcpy(&self->f54, &$tmp, sizeof(self->f54));
    ACTON_STORE_ATTR(self, f55, $step_deserialize(state));
    $tmp = $val_deserialize(state);
    memcpy(&self->f56, &$tmp, sizeof(self->f56));
    ACTON_STORE_ATTR(self, f57, $step_deserialize(state));
    $tmp = $val_deserialize(state);
    memcpy(&self->f58, &$tmp, sizeof(self->f58));
    ACTON_STORE_ATTR(self, f59, $step_deserialize(state));
    $tmp = $val_deserialize(state);
    memcpy(&self->f60, &$tmp, sizeof(self->f60));
    ACTON_STORE_ATTR(self, f61, $step_deserialize(state));
    $tmp = $val_deserialize(state);
    memcpy(&self->f62, &$tmp, sizeof(self->f62));
    ACTON_STORE_ATTR(self, f63, $step_deserialize(state));
    $tmp = $val_deserialize(state);
    memcpy(&self->f64, &$tmp, sizeof(self->f64));
    ACTON_STORE_ATTR(self, f65, $step_deserialize(state));
    $tmp = $val_deserialize(state);
    memcpy(&self->f66, &$tmp, sizeof(self->f66));
    ACTON_STORE_ATTR(self, f67, $step_deserialize(state));
    $tmp = $val_deserialize(state);
    memcpy(&self->f68, &$tmp, sizeof(self->f68));
    ACTON_STORE_ATTR(self, f69, $step_deserialize(state));
    return self;
}
gc_field_listsQ_Wide gc_field_listsQ_WideG_new(int64_t G_1, B_str G_2) {
    gc_field_listsQ_Wide $tmp = acton_new(sizeof(struct gc_field_listsQ_Wide), &gc_field_listsQ_WideG_methods, gc_field_listsQ_WideG_GCKIND);
    gc_field_listsQ_WideG_methods.G_init($tmp);
    gc_field_listsQ_WideG_methods.__init__($tmp, G_1, G_2);
    return $tmp;
}
struct gc_field_listsQ_WideG_class gc_field_listsQ_WideG_methods;
B_value gc_field_listsQ_SubOptionalsD___get_attr__ (gc_field_listsQ_SubOptionals self, B_str name) {
    if (name->nbytes == sizeof("oi") - 1 && memcmp(name->str, "oi", sizeof("oi") - 1) == 0) {
        return (B_value)gc_field_listsQ_SubOptionalsG_optional_box_oi(self);
    }
    if (name->nbytes == sizeof("of") - 1 && memcmp(name->str, "of", sizeof("of") - 1) == 0) {
        return (B_value)gc_field_listsQ_SubOptionalsG_optional_box_of(self);
    }
    if (name->nbytes == sizeof("ob") - 1 && memcmp(name->str, "ob", sizeof("ob") - 1) == 0) {
        return (B_value)gc_field_listsQ_SubOptionalsG_optional_box_ob(self);
    }
    if (name->nbytes == sizeof("o8") - 1 && memcmp(name->str, "o8", sizeof("o8") - 1) == 0) {
        return (B_value)gc_field_listsQ_SubOptionalsG_optional_box_o8(self);
    }
    if (name->nbytes == sizeof("s") - 1 && memcmp(name->str, "s", sizeof("s") - 1) == 0) {
        return (B_value)(self->s);
    }
    if (name->nbytes == sizeof("ol") - 1 && memcmp(name->str, "ol", sizeof("ol") - 1) == 0) {
        return (B_value)(self->ol);
    }
    if (name->nbytes == sizeof("oj") - 1 && memcmp(name->str, "oj", sizeof("oj") - 1) == 0) {
        return (B_value)gc_field_listsQ_SubOptionalsG_optional_box_oj(self);
    }
    if (name->nbytes == sizeof("t") - 1 && memcmp(name->str, "t", sizeof("t") - 1) == 0) {
        return (B_value)(self->t);
    }
    return B_None;
}
B_NoneType gc_field_listsQ_SubOptionalsG_init (gc_field_listsQ_SubOptionals self) {
    ((B_NoneType (*) (gc_field_listsQ_Optionals))gc_field_listsQ_OptionalsG_methods.G_init)(((gc_field_listsQ_Optionals)self));
    return B_None;
}
#line 247 "test/src/gc_field_lists.act"
B_NoneType gc_field_listsQ_SubOptionalsD___init__ (gc_field_listsQ_SubOptionals self, B_str s) {
    #line 248 "test/src/gc_field_lists.act"
    ((B_NoneType (*) (gc_field_listsQ_Optionals, B_str))gc_field_listsQ_OptionalsG_methods.__init__)(((gc_field_listsQ_Optionals)self), s);
    #line 249 "test/src/gc_field_lists.act"
    gc_field_listsQ_SubOptionalsG_optional_set_oj(((gc_field_listsQ_SubOptionals)(self)), B_optional_int_some(2LL));
    #line 250 "test/src/gc_field_lists.act"
    ((gc_field_listsQ_SubOptionals)(self))->t = s;
    return B_None;
}
void gc_field_listsQ_SubOptionalsD___serialize__ (gc_field_listsQ_SubOptionals self, $Serial$state state) {
    $step_serialize(gc_field_listsQ_SubOptionalsG_optional_box_oi(self), state);
    $step_serialize(gc_field_listsQ_SubOptionalsG_optional_box_of(self), state);
    $step_serialize(gc_field_listsQ_SubOptionalsG_optional_box_ob(self), state);
    $step_serialize(gc_field_listsQ_SubOptionalsG_optional_box_o8(self), state);
    $step_serialize(self->s, state);
    $step_serialize(self->ol, state);
    $step_serialize(gc_field_listsQ_SubOptionalsG_optional_box_oj(self), state);
    $step_serialize(self->t, state);
}
gc_field_listsQ_SubOptionals gc_field_listsQ_SubOptionalsD___deserialize__ (gc_field_listsQ_SubOptionals self, $Serial$state state) {
    $WORD $tmp;
    if (!self) {
        self = acton_new(sizeof(struct gc_field_listsQ_SubOptionals), &gc_field_listsQ_SubOptionalsG_methods, gc_field_listsQ_SubOptionalsG_GCKIND);
        gc_field_listsQ_SubOptionalsG_optional_init(self);
        if (!state) {
            return self;
        }
        $DREGISTER(self, state);
    }
    gc_field_listsQ_SubOptionalsG_optional_set_oi(self, B_optional_int_from_box($step_deserialize(state)));
    gc_field_listsQ_SubOptionalsG_optional_set_of(self, B_optional_float_from_box($step_deserialize(state)));
    gc_field_listsQ_SubOptionalsG_optional_set_ob(self, B_optional_bool_from_box($step_deserialize(state)));
    gc_field_listsQ_SubOptionalsG_optional_set_o8(self, B_optional_u8_from_box($step_deserialize(state)));
    ACTON_STORE_ATTR(self, s, $step_deserialize(state));
    ACTON_STORE_ATTR(self, ol, $step_deserialize(state));
    gc_field_listsQ_SubOptionalsG_optional_set_oj(self, B_optional_int_from_box($step_deserialize(state)));
    ACTON_STORE_ATTR(self, t, $step_deserialize(state));
    return self;
}
gc_field_listsQ_SubOptionals gc_field_listsQ_SubOptionalsG_new(B_str G_1) {
    gc_field_listsQ_SubOptionals $tmp = acton_new(sizeof(struct gc_field_listsQ_SubOptionals), &gc_field_listsQ_SubOptionalsG_methods, gc_field_listsQ_SubOptionalsG_GCKIND);
    gc_field_listsQ_SubOptionalsG_optional_init($tmp);
    gc_field_listsQ_SubOptionalsG_methods.G_init($tmp);
    gc_field_listsQ_SubOptionalsG_methods.__init__($tmp, G_1);
    return $tmp;
}
struct gc_field_listsQ_SubOptionalsG_class gc_field_listsQ_SubOptionalsG_methods;
B_value gc_field_listsQ_FaultD___get_attr__ (gc_field_listsQ_Fault self, B_str name) {
    if (name->nbytes == sizeof("error_message") - 1 && memcmp(name->str, "error_message", sizeof("error_message") - 1) == 0) {
        return (B_value)(self->error_message);
    }
    if (name->nbytes == sizeof("_exception_show") - 1 && memcmp(name->str, "_exception_show", sizeof("_exception_show") - 1) == 0) {
        return (B_value)(self->_exception_show);
    }
    if (name->nbytes == sizeof("code") - 1 && memcmp(name->str, "code", sizeof("code") - 1) == 0) {
        return (B_value)toB_int(self->code);
    }
    return B_None;
}
B_NoneType gc_field_listsQ_FaultG_init (gc_field_listsQ_Fault self) {
    return B_None;
}
#line 257 "test/src/gc_field_lists.act"
B_NoneType gc_field_listsQ_FaultD___init__ (gc_field_listsQ_Fault self, int64_t code) {
    #line 258 "test/src/gc_field_lists.act"
    ((gc_field_listsQ_Fault)(self))->error_message = ((B_str)&gc_field_listsQ_str$0);
    #line 259 "test/src/gc_field_lists.act"
    ((gc_field_listsQ_Fault)(self))->code = code;
    return B_None;
}
void gc_field_listsQ_FaultD___serialize__ (gc_field_listsQ_Fault self, $Serial$state state) {
    $step_serialize(self->error_message, state);
    $step_serialize(self->_exception_show, state);
    $val_serialize(I64_ID, &self->code, state);
}
gc_field_listsQ_Fault gc_field_listsQ_FaultD___deserialize__ (gc_field_listsQ_Fault self, $Serial$state state) {
    $WORD $tmp;
    if (!self) {
        self = acton_new(sizeof(struct gc_field_listsQ_Fault), &gc_field_listsQ_FaultG_methods, gc_field_listsQ_FaultG_GCKIND);
        if (!state) {
            return self;
        }
        $DREGISTER(self, state);
    }
    ACTON_STORE_ATTR(self, error_message, $step_deserialize(state));
    ACTON_STORE_ATTR(self, _exception_show, $step_deserialize(state));
    $tmp = $val_deserialize(state);
    memcpy(&self->code, &$tmp, sizeof(self->code));
    return self;
}
gc_field_listsQ_Fault gc_field_listsQ_FaultG_new(int64_t G_1) {
    gc_field_listsQ_Fault $tmp = acton_new(sizeof(struct gc_field_listsQ_Fault), &gc_field_listsQ_FaultG_methods, gc_field_listsQ_FaultG_GCKIND);
    $tmp->_exception_show = NULL;
    gc_field_listsQ_FaultG_methods.G_init($tmp);
    gc_field_listsQ_FaultG_methods.__init__($tmp, G_1);
    return $tmp;
}
struct gc_field_listsQ_FaultG_class gc_field_listsQ_FaultG_methods;
B_value gc_field_listsQ_NativeD___get_attr__ (gc_field_listsQ_Native self, B_str name) {
    if (name->nbytes == sizeof("count") - 1 && memcmp(name->str, "count", sizeof("count") - 1) == 0) {
        return (B_value)toB_int(self->count);
    }
    return B_None;
}
B_NoneType gc_field_listsQ_NativeG_init (gc_field_listsQ_Native self) {
    return B_None;
}
B_NoneType gc_field_listsQ_NativeD___init__ (gc_field_listsQ_Native self, int64_t count);
/*
#line 266 "test/src/gc_field_lists.act"
B_NoneType gc_field_listsQ_NativeD___init__ (gc_field_listsQ_Native self, int64_t count) {
    #line 267 "test/src/gc_field_lists.act"
    // NotImplemented
}
*/
#ifndef gc_field_listsQ_NativeG_CUSTOM_SERIALIZATION
void gc_field_listsQ_NativeD___serialize__ (gc_field_listsQ_Native self, $Serial$state state) {
    $val_serialize(I64_ID, &self->count, state);
}
gc_field_listsQ_Native gc_field_listsQ_NativeD___deserialize__ (gc_field_listsQ_Native self, $Serial$state state) {
    $WORD $tmp;
    if (!self) {
        self = acton_new(sizeof(struct gc_field_listsQ_Native), &gc_field_listsQ_NativeG_methods, gc_field_listsQ_NativeG_GCKIND);
        if (!state) {
            return self;
        }
        $DREGISTER(self, state);
    }
    $tmp = $val_deserialize(state);
    memcpy(&self->count, &$tmp, sizeof(self->count));
    return self;
}
#endif
gc_field_listsQ_Native gc_field_listsQ_NativeG_new(int64_t G_1) {
    gc_field_listsQ_Native $tmp = acton_new(sizeof(struct gc_field_listsQ_Native), &gc_field_listsQ_NativeG_methods, gc_field_listsQ_NativeG_GCKIND);
    gc_field_listsQ_NativeG_methods.G_init($tmp);
    gc_field_listsQ_NativeG_methods.__init__($tmp, G_1);
    return $tmp;
}
struct gc_field_listsQ_NativeG_class gc_field_listsQ_NativeG_methods;
B_tuple gc_field_listsQ_L_1pureD___eval__ (gc_field_listsQ_L_1pure L_self) {
    int64_t k = ((int64_t)((gc_field_listsQ_L_1pure)(L_self))->k);
    B_str s = ((gc_field_listsQ_L_1pure)(L_self))->s;
    return $NEWTUPLE(2, toB_int(k), s);
}
_Static_assert(offsetof(struct gc_field_listsQ_L_1pureG_class, __eval__) == offsetof(struct $pureG_class, __eval__) && sizeof(((gc_field_listsQ_L_1pure)0)->$class->__eval__) == sizeof((($pure)0)->$class->__eval__), "Closure adapter slot mismatch");
static const struct $ClosureField gc_field_listsQ_L_1pureD_fields[] = {
    {offsetof(struct gc_field_listsQ_L_1pure, k), sizeof(((gc_field_listsQ_L_1pure)0)->k), I64_ID},
    {offsetof(struct gc_field_listsQ_L_1pure, s), sizeof(((gc_field_listsQ_L_1pure)0)->s), $CLOSURE_REF},
};
static const struct $ClosureLayout gc_field_listsQ_L_1pureD_layout = {
    sizeof(struct gc_field_listsQ_L_1pure), ($SerializableG_class)&gc_field_listsQ_L_1pureG_methods, gc_field_listsQ_L_1pureG_GCKIND, 2, gc_field_listsQ_L_1pureD_fields
};
void gc_field_listsQ_L_1pureD___serialize__(gc_field_listsQ_L_1pure self, $Serial$state state) {
    $closure_serialize(self, &gc_field_listsQ_L_1pureD_layout, state);
}
gc_field_listsQ_L_1pure gc_field_listsQ_L_1pureD___deserialize__(gc_field_listsQ_L_1pure self, $Serial$state state) {
    return $closure_deserialize(self, &gc_field_listsQ_L_1pureD_layout, state);
}
gc_field_listsQ_L_1pure gc_field_listsQ_L_1pureG_new(int64_t G_1, B_str G_2) {
    gc_field_listsQ_L_1pure $tmp = acton_new(sizeof(struct gc_field_listsQ_L_1pure), &gc_field_listsQ_L_1pureG_methods, gc_field_listsQ_L_1pureG_GCKIND);
    $tmp->k = G_1;
    $tmp->s = G_2;
    return $tmp;
}
struct gc_field_listsQ_L_1pureG_class gc_field_listsQ_L_1pureG_methods;
#line 269 "test/src/gc_field_lists.act"
$pure gc_field_listsQ_capture (int64_t k, B_str s) {
    #line 270 "test/src/gc_field_lists.act"
    return (($pure)gc_field_listsQ_L_1pureG_new(k, s));
}
$R gc_field_listsQ_L_2procD___call__ (gc_field_listsQ_L_2proc L_self, $Cont C_cont) {
    gc_field_listsQ_Worker self = ((gc_field_listsQ_L_2proc)(L_self))->self;
    int64_t n = ((int64_t)((gc_field_listsQ_L_2proc)(L_self))->n);
    return (($R (*) ($WORD, $Cont, int64_t))((gc_field_listsQ_Worker)(self))->$class->workG_local)(self, C_cont, n);
}
static const struct $ClosureField gc_field_listsQ_L_2procD_fields[] = {
    {offsetof(struct gc_field_listsQ_L_2proc, self), sizeof(((gc_field_listsQ_L_2proc)0)->self), $CLOSURE_REF},
    {offsetof(struct gc_field_listsQ_L_2proc, n), sizeof(((gc_field_listsQ_L_2proc)0)->n), I64_ID},
};
static const struct $ClosureLayout gc_field_listsQ_L_2procD_layout = {
    sizeof(struct gc_field_listsQ_L_2proc), ($SerializableG_class)&gc_field_listsQ_L_2procG_methods, gc_field_listsQ_L_2procG_GCKIND, 2, gc_field_listsQ_L_2procD_fields
};
void gc_field_listsQ_L_2procD___serialize__(gc_field_listsQ_L_2proc self, $Serial$state state) {
    $closure_serialize(self, &gc_field_listsQ_L_2procD_layout, state);
}
gc_field_listsQ_L_2proc gc_field_listsQ_L_2procD___deserialize__(gc_field_listsQ_L_2proc self, $Serial$state state) {
    return $closure_deserialize(self, &gc_field_listsQ_L_2procD_layout, state);
}
gc_field_listsQ_L_2proc gc_field_listsQ_L_2procG_new(gc_field_listsQ_Worker G_1, int64_t G_2) {
    gc_field_listsQ_L_2proc $tmp = acton_new(sizeof(struct gc_field_listsQ_L_2proc), &gc_field_listsQ_L_2procG_methods, gc_field_listsQ_L_2procG_GCKIND);
    $tmp->self = G_1;
    $tmp->n = G_2;
    return $tmp;
}
struct gc_field_listsQ_L_2procG_class gc_field_listsQ_L_2procG_methods;
$R gc_field_listsQ_L_3C_2cont (gc_field_listsQ_Counter self, int64_t total, $Cont C_cont, B_NoneType C_3res) {
    ((gc_field_listsQ_Counter)(self))->count += total;
    #line 286 "test/src/gc_field_lists.act"
    ((gc_field_listsQ_Counter)(self))->ratio = (((double)(((double)((gc_field_listsQ_Counter)(self))->ratio) / 2.0)));
    return $R_CONT(C_cont, toB_int(total));
}
$R gc_field_listsQ_L_7ContD___call__ (gc_field_listsQ_L_7Cont L_self, B_NoneType G_skip) {
    int64_t total = ((int64_t)((gc_field_listsQ_L_7Cont)(L_self))->total);
    B_Iterator N_2iter = ((gc_field_listsQ_L_7Cont)(L_self))->N_2iter;
    gc_field_listsQ_Counter self = ((gc_field_listsQ_L_7Cont)(L_self))->self;
    $Cont C_cont = ((gc_field_listsQ_L_7Cont)(L_self))->C_cont;
    return gc_field_listsQ_L_4C_4loop(N_2iter, self, C_cont, G_skip, total);
}
static const struct $ClosureField gc_field_listsQ_L_7ContD_fields[] = {
    {offsetof(struct gc_field_listsQ_L_7Cont, total), sizeof(((gc_field_listsQ_L_7Cont)0)->total), I64_ID},
    {offsetof(struct gc_field_listsQ_L_7Cont, N_2iter), sizeof(((gc_field_listsQ_L_7Cont)0)->N_2iter), $CLOSURE_REF},
    {offsetof(struct gc_field_listsQ_L_7Cont, self), sizeof(((gc_field_listsQ_L_7Cont)0)->self), $CLOSURE_REF},
    {offsetof(struct gc_field_listsQ_L_7Cont, C_cont), sizeof(((gc_field_listsQ_L_7Cont)0)->C_cont), $CLOSURE_REF},
};
static const struct $ClosureLayout gc_field_listsQ_L_7ContD_layout = {
    sizeof(struct gc_field_listsQ_L_7Cont), ($SerializableG_class)&gc_field_listsQ_L_7ContG_methods, gc_field_listsQ_L_7ContG_GCKIND, 4, gc_field_listsQ_L_7ContD_fields
};
void gc_field_listsQ_L_7ContD___serialize__(gc_field_listsQ_L_7Cont self, $Serial$state state) {
    $closure_serialize(self, &gc_field_listsQ_L_7ContD_layout, state);
}
gc_field_listsQ_L_7Cont gc_field_listsQ_L_7ContD___deserialize__(gc_field_listsQ_L_7Cont self, $Serial$state state) {
    return $closure_deserialize(self, &gc_field_listsQ_L_7ContD_layout, state);
}
gc_field_listsQ_L_7Cont gc_field_listsQ_L_7ContG_new(int64_t G_1, B_Iterator G_2, gc_field_listsQ_Counter G_3, $Cont G_4) {
    gc_field_listsQ_L_7Cont $tmp = acton_new(sizeof(struct gc_field_listsQ_L_7Cont), &gc_field_listsQ_L_7ContG_methods, gc_field_listsQ_L_7ContG_GCKIND);
    $tmp->total = G_1;
    $tmp->N_2iter = G_2;
    $tmp->self = G_3;
    $tmp->C_cont = G_4;
    return $tmp;
}
struct gc_field_listsQ_L_7ContG_class gc_field_listsQ_L_7ContG_methods;
$R gc_field_listsQ_L_6C_8cont (B_Iterator N_2iter, gc_field_listsQ_Counter self, $Cont C_cont, int64_t C_9res, int64_t total) {
    int64_t C_1pre = C_9res;
    total += C_1pre;
    return $R_CONT((($Cont)gc_field_listsQ_L_7ContG_new(total, N_2iter, self, C_cont)), B_None);
}
$R gc_field_listsQ_L_8ContD___call__ (gc_field_listsQ_L_8Cont L_self, B_int C_9res) {
    int64_t total = ((int64_t)((gc_field_listsQ_L_8Cont)(L_self))->total);
    B_Iterator N_2iter = ((gc_field_listsQ_L_8Cont)(L_self))->N_2iter;
    gc_field_listsQ_Counter self = ((gc_field_listsQ_L_8Cont)(L_self))->self;
    $Cont C_cont = ((gc_field_listsQ_L_8Cont)(L_self))->C_cont;
    return gc_field_listsQ_L_6C_8cont(N_2iter, self, C_cont, ((B_int)C_9res)->val, total);
}
_Static_assert($CLOSURE_FIELD_EQ(gc_field_listsQ_L_8Cont, total, gc_field_listsQ_L_7Cont, total) && $CLOSURE_FIELD_EQ(gc_field_listsQ_L_8Cont, N_2iter, gc_field_listsQ_L_7Cont, N_2iter) && $CLOSURE_FIELD_EQ(gc_field_listsQ_L_8Cont, self, gc_field_listsQ_L_7Cont, self) && $CLOSURE_FIELD_EQ(gc_field_listsQ_L_8Cont, C_cont, gc_field_listsQ_L_7Cont, C_cont), "Closure capture layout mismatch");
static const struct $ClosureLayout gc_field_listsQ_L_8ContD_layout = {
    sizeof(struct gc_field_listsQ_L_8Cont), ($SerializableG_class)&gc_field_listsQ_L_8ContG_methods, gc_field_listsQ_L_8ContG_GCKIND, 4, gc_field_listsQ_L_7ContD_fields
};
void gc_field_listsQ_L_8ContD___serialize__(gc_field_listsQ_L_8Cont self, $Serial$state state) {
    $closure_serialize(self, &gc_field_listsQ_L_8ContD_layout, state);
}
gc_field_listsQ_L_8Cont gc_field_listsQ_L_8ContD___deserialize__(gc_field_listsQ_L_8Cont self, $Serial$state state) {
    return $closure_deserialize(self, &gc_field_listsQ_L_8ContD_layout, state);
}
gc_field_listsQ_L_8Cont gc_field_listsQ_L_8ContG_new(int64_t G_1, B_Iterator G_2, gc_field_listsQ_Counter G_3, $Cont G_4) {
    gc_field_listsQ_L_8Cont $tmp = acton_new(sizeof(struct gc_field_listsQ_L_8Cont), &gc_field_listsQ_L_8ContG_methods, gc_field_listsQ_L_8ContG_GCKIND);
    $tmp->total = G_1;
    $tmp->N_2iter = G_2;
    $tmp->self = G_3;
    $tmp->C_cont = G_4;
    return $tmp;
}
struct gc_field_listsQ_L_8ContG_class gc_field_listsQ_L_8ContG_methods;
$R gc_field_listsQ_L_9ContD___call__ (gc_field_listsQ_L_9Cont L_self, B_NoneType G_1) {
    gc_field_listsQ_Counter self = ((gc_field_listsQ_L_9Cont)(L_self))->self;
    int64_t total = ((int64_t)((gc_field_listsQ_L_9Cont)(L_self))->total);
    $Cont C_cont = ((gc_field_listsQ_L_9Cont)(L_self))->C_cont;
    return gc_field_listsQ_L_3C_2cont(self, total, C_cont, G_1);
}
static const struct $ClosureField gc_field_listsQ_L_9ContD_fields[] = {
    {offsetof(struct gc_field_listsQ_L_9Cont, self), sizeof(((gc_field_listsQ_L_9Cont)0)->self), $CLOSURE_REF},
    {offsetof(struct gc_field_listsQ_L_9Cont, total), sizeof(((gc_field_listsQ_L_9Cont)0)->total), I64_ID},
    {offsetof(struct gc_field_listsQ_L_9Cont, C_cont), sizeof(((gc_field_listsQ_L_9Cont)0)->C_cont), $CLOSURE_REF},
};
static const struct $ClosureLayout gc_field_listsQ_L_9ContD_layout = {
    sizeof(struct gc_field_listsQ_L_9Cont), ($SerializableG_class)&gc_field_listsQ_L_9ContG_methods, gc_field_listsQ_L_9ContG_GCKIND, 3, gc_field_listsQ_L_9ContD_fields
};
void gc_field_listsQ_L_9ContD___serialize__(gc_field_listsQ_L_9Cont self, $Serial$state state) {
    $closure_serialize(self, &gc_field_listsQ_L_9ContD_layout, state);
}
gc_field_listsQ_L_9Cont gc_field_listsQ_L_9ContD___deserialize__(gc_field_listsQ_L_9Cont self, $Serial$state state) {
    return $closure_deserialize(self, &gc_field_listsQ_L_9ContD_layout, state);
}
gc_field_listsQ_L_9Cont gc_field_listsQ_L_9ContG_new(gc_field_listsQ_Counter G_1, int64_t G_2, $Cont G_3) {
    gc_field_listsQ_L_9Cont $tmp = acton_new(sizeof(struct gc_field_listsQ_L_9Cont), &gc_field_listsQ_L_9ContG_methods, gc_field_listsQ_L_9ContG_GCKIND);
    $tmp->self = G_1;
    $tmp->total = G_2;
    $tmp->C_cont = G_3;
    return $tmp;
}
struct gc_field_listsQ_L_9ContG_class gc_field_listsQ_L_9ContG_methods;
$R gc_field_listsQ_L_5C_6cont (B_Iterator N_2iter, gc_field_listsQ_Counter self, $Cont C_cont, B_NoneType C_7res, int64_t total) {
    $MaybeWord N_3maybe;
    B_Iterator N_3maybeG_next_iter = N_2iter;
    N_3maybe.just = N_3maybeG_next_iter->$class->__next__(N_3maybeG_next_iter, &N_3maybe.val);
    if (N_3maybe.just) {
        int64_t i = ((B_int)N_3maybe.val)->val;
        return $AWAIT((($Cont)gc_field_listsQ_L_8ContG_new(total, N_2iter, self, C_cont)), ((B_Msg (*) ($WORD, int64_t))((gc_field_listsQ_Worker)(((gc_field_listsQ_Counter)(self))->CounterD_gc_field_listsD_wG_capture))->$class->work)(((gc_field_listsQ_Counter)(self))->CounterD_gc_field_listsD_wG_capture, i));
    }
    else {
        return $R_CONT((($Cont)gc_field_listsQ_L_9ContG_new(self, total, C_cont)), B_None);
    }
}
$R gc_field_listsQ_L_10ContD___call__ (gc_field_listsQ_L_10Cont L_self, B_NoneType G_skip) {
    int64_t total = ((int64_t)((gc_field_listsQ_L_10Cont)(L_self))->total);
    B_Iterator N_2iter = ((gc_field_listsQ_L_10Cont)(L_self))->N_2iter;
    gc_field_listsQ_Counter self = ((gc_field_listsQ_L_10Cont)(L_self))->self;
    $Cont C_cont = ((gc_field_listsQ_L_10Cont)(L_self))->C_cont;
    return gc_field_listsQ_L_5C_6cont(N_2iter, self, C_cont, G_skip, total);
}
_Static_assert($CLOSURE_FIELD_EQ(gc_field_listsQ_L_10Cont, total, gc_field_listsQ_L_7Cont, total) && $CLOSURE_FIELD_EQ(gc_field_listsQ_L_10Cont, N_2iter, gc_field_listsQ_L_7Cont, N_2iter) && $CLOSURE_FIELD_EQ(gc_field_listsQ_L_10Cont, self, gc_field_listsQ_L_7Cont, self) && $CLOSURE_FIELD_EQ(gc_field_listsQ_L_10Cont, C_cont, gc_field_listsQ_L_7Cont, C_cont), "Closure capture layout mismatch");
static const struct $ClosureLayout gc_field_listsQ_L_10ContD_layout = {
    sizeof(struct gc_field_listsQ_L_10Cont), ($SerializableG_class)&gc_field_listsQ_L_10ContG_methods, gc_field_listsQ_L_10ContG_GCKIND, 4, gc_field_listsQ_L_7ContD_fields
};
void gc_field_listsQ_L_10ContD___serialize__(gc_field_listsQ_L_10Cont self, $Serial$state state) {
    $closure_serialize(self, &gc_field_listsQ_L_10ContD_layout, state);
}
gc_field_listsQ_L_10Cont gc_field_listsQ_L_10ContD___deserialize__(gc_field_listsQ_L_10Cont self, $Serial$state state) {
    return $closure_deserialize(self, &gc_field_listsQ_L_10ContD_layout, state);
}
gc_field_listsQ_L_10Cont gc_field_listsQ_L_10ContG_new(int64_t G_1, B_Iterator G_2, gc_field_listsQ_Counter G_3, $Cont G_4) {
    gc_field_listsQ_L_10Cont $tmp = acton_new(sizeof(struct gc_field_listsQ_L_10Cont), &gc_field_listsQ_L_10ContG_methods, gc_field_listsQ_L_10ContG_GCKIND);
    $tmp->total = G_1;
    $tmp->N_2iter = G_2;
    $tmp->self = G_3;
    $tmp->C_cont = G_4;
    return $tmp;
}
struct gc_field_listsQ_L_10ContG_class gc_field_listsQ_L_10ContG_methods;
$R gc_field_listsQ_L_4C_4loop (B_Iterator N_2iter, gc_field_listsQ_Counter self, $Cont C_cont, B_NoneType C_5res, int64_t total) {
    if (true) {
        if (true) {
            return $R_CONT((($Cont)gc_field_listsQ_L_10ContG_new(total, N_2iter, self, C_cont)), B_None);
        }
        else {
            return $R_CONT((($Cont)gc_field_listsQ_L_9ContG_new(self, total, C_cont)), B_None);
        }
    }
    else {
        return $R_CONT((($Cont)gc_field_listsQ_L_9ContG_new(self, total, C_cont)), B_None);
    }
}
$R gc_field_listsQ_L_11procD___call__ (gc_field_listsQ_L_11proc L_self, $Cont C_cont) {
    gc_field_listsQ_Counter self = ((gc_field_listsQ_L_11proc)(L_self))->self;
    int64_t n = ((int64_t)((gc_field_listsQ_L_11proc)(L_self))->n);
    return (($R (*) ($WORD, $Cont, int64_t))((gc_field_listsQ_Counter)(self))->$class->runG_local)(self, C_cont, n);
}
_Static_assert($CLOSURE_FIELD_EQ(gc_field_listsQ_L_11proc, self, gc_field_listsQ_L_2proc, self) && $CLOSURE_FIELD_EQ(gc_field_listsQ_L_11proc, n, gc_field_listsQ_L_2proc, n), "Closure capture layout mismatch");
static const struct $ClosureLayout gc_field_listsQ_L_11procD_layout = {
    sizeof(struct gc_field_listsQ_L_11proc), ($SerializableG_class)&gc_field_listsQ_L_11procG_methods, gc_field_listsQ_L_11procG_GCKIND, 2, gc_field_listsQ_L_2procD_fields
};
void gc_field_listsQ_L_11procD___serialize__(gc_field_listsQ_L_11proc self, $Serial$state state) {
    $closure_serialize(self, &gc_field_listsQ_L_11procD_layout, state);
}
gc_field_listsQ_L_11proc gc_field_listsQ_L_11procD___deserialize__(gc_field_listsQ_L_11proc self, $Serial$state state) {
    return $closure_deserialize(self, &gc_field_listsQ_L_11procD_layout, state);
}
gc_field_listsQ_L_11proc gc_field_listsQ_L_11procG_new(gc_field_listsQ_Counter G_1, int64_t G_2) {
    gc_field_listsQ_L_11proc $tmp = acton_new(sizeof(struct gc_field_listsQ_L_11proc), &gc_field_listsQ_L_11procG_methods, gc_field_listsQ_L_11procG_GCKIND);
    $tmp->self = G_1;
    $tmp->n = G_2;
    return $tmp;
}
struct gc_field_listsQ_L_11procG_class gc_field_listsQ_L_11procG_methods;
B_NoneType gc_field_listsQ_WorkerD___init__ (gc_field_listsQ_Worker self) {
    ((B_NoneType (*) (B_Actor))B_ActorG_methods.__init__)(acton_wbar_object(((B_Actor)self), sizeof(struct B_Actor)));
    ((B_Actor)self);
    return B_None;
}
#line 273 "test/src/gc_field_lists.act"
$R gc_field_listsQ_WorkerD_workG_local (gc_field_listsQ_Worker self, $Cont C_cont, int64_t n) {
    int64_t N_tmp = (((int64_t)(n * 2LL)));
    return $R_CONT(C_cont, toB_int(N_tmp));
}
B_Msg gc_field_listsQ_WorkerD_work (gc_field_listsQ_Worker self, int64_t n) {
    return ((B_Msg)$ASYNC(((B_Actor)self), (($Cont)gc_field_listsQ_L_2procG_new(self, n))));
}
void gc_field_listsQ_WorkerD___serialize__ (gc_field_listsQ_Worker self, $Serial$state state) {
    B_ActorG_methods.__serialize__((B_Actor)self, state);
}
gc_field_listsQ_Worker gc_field_listsQ_WorkerD___deserialize__ (gc_field_listsQ_Worker self, $Serial$state state) {
    $WORD $tmp;
    if (!self) {
        self = acton_new(sizeof(struct gc_field_listsQ_Worker), &gc_field_listsQ_WorkerG_methods, gc_field_listsQ_WorkerG_GCKIND);
        if (!state) {
            return self;
        }
        $DREGISTER(self, state);
    }
    B_ActorG_methods.__deserialize__((B_Actor)self, state);
    return self;
}
void gc_field_listsQ_WorkerD_GCfinalizer (void *obj, void *cdata) {
    gc_field_listsQ_Worker self = (gc_field_listsQ_Worker)obj;
    self->$class->__cleanup__(self);
}
gc_field_listsQ_Worker gc_field_listsQ_WorkerG_new() {
    gc_field_listsQ_Worker $tmp = acton_new(sizeof(struct gc_field_listsQ_Worker), &gc_field_listsQ_WorkerG_methods, gc_field_listsQ_WorkerG_GCKIND);
    gc_field_listsQ_WorkerG_methods.__init__($tmp);
    return $tmp;
}
struct gc_field_listsQ_WorkerG_class gc_field_listsQ_WorkerG_methods;
B_NoneType gc_field_listsQ_CounterD___init__ (gc_field_listsQ_Counter self, gc_field_listsQ_Worker w) {
    ACTON_STORE_ATTR(((gc_field_listsQ_Counter)(self)), CounterD_gc_field_listsD_wG_capture, w);
    ((B_NoneType (*) (B_Actor))B_ActorG_methods.__init__)(acton_wbar_object(((B_Actor)self), sizeof(struct B_Actor)));
    ((B_Actor)self);
    #line 277 "test/src/gc_field_lists.act"
    ((gc_field_listsQ_Counter)(self))->count = 0LL;
    #line 278 "test/src/gc_field_lists.act"
    ((gc_field_listsQ_Counter)(self))->ratio = 0.5;
    #line 279 "test/src/gc_field_lists.act"
    ACTON_STORE_ATTR(((gc_field_listsQ_Counter)(self)), label, (&ascii_char_strs[99]));
    return B_None;
}
#line 281 "test/src/gc_field_lists.act"
$R gc_field_listsQ_CounterD_runG_local (gc_field_listsQ_Counter self, $Cont C_cont, int64_t n) {
    #line 282 "test/src/gc_field_lists.act"
    int64_t total = 0LL;
    B_range N_2iter = $rangeD_U_new(0LL, n, 1LL);
    return gc_field_listsQ_L_4C_4loop((B_Iterator)N_2iter, self, C_cont, B_None, total);
}
B_Msg gc_field_listsQ_CounterD_run (gc_field_listsQ_Counter self, int64_t n) {
    return ((B_Msg)$ASYNC(((B_Actor)self), (($Cont)gc_field_listsQ_L_11procG_new(self, n))));
}
void gc_field_listsQ_CounterD___serialize__ (gc_field_listsQ_Counter self, $Serial$state state) {
    B_ActorG_methods.__serialize__((B_Actor)self, state);
    $step_serialize(self->CounterD_gc_field_listsD_wG_capture, state);
    $val_serialize(I64_ID, &self->count, state);
    $val_serialize(FLOAT_ID, &self->ratio, state);
    $step_serialize(self->label, state);
}
gc_field_listsQ_Counter gc_field_listsQ_CounterD___deserialize__ (gc_field_listsQ_Counter self, $Serial$state state) {
    $WORD $tmp;
    if (!self) {
        self = acton_new(sizeof(struct gc_field_listsQ_Counter), &gc_field_listsQ_CounterG_methods, gc_field_listsQ_CounterG_GCKIND);
        if (!state) {
            return self;
        }
        $DREGISTER(self, state);
    }
    B_ActorG_methods.__deserialize__((B_Actor)self, state);
    ACTON_STORE_ATTR(self, CounterD_gc_field_listsD_wG_capture, $step_deserialize(state));
    $tmp = $val_deserialize(state);
    memcpy(&self->count, &$tmp, sizeof(self->count));
    $tmp = $val_deserialize(state);
    memcpy(&self->ratio, &$tmp, sizeof(self->ratio));
    ACTON_STORE_ATTR(self, label, $step_deserialize(state));
    return self;
}
void gc_field_listsQ_CounterD_GCfinalizer (void *obj, void *cdata) {
    gc_field_listsQ_Counter self = (gc_field_listsQ_Counter)obj;
    self->$class->__cleanup__(self);
}
gc_field_listsQ_Counter gc_field_listsQ_CounterG_new(gc_field_listsQ_Worker G_1) {
    gc_field_listsQ_Counter $tmp = acton_new(sizeof(struct gc_field_listsQ_Counter), &gc_field_listsQ_CounterG_methods, gc_field_listsQ_CounterG_GCKIND);
    gc_field_listsQ_CounterG_methods.__init__($tmp, G_1);
    return $tmp;
}
struct gc_field_listsQ_CounterG_class gc_field_listsQ_CounterG_methods;
gc_field_listsQ_Worker gc_field_listsQ_WorkerG_newact () {
    B_Actor N_construction_parent = $ConstructionBegin();
    gc_field_listsQ_Worker G_act;
    {
        struct JumpBuf $frame;
        if ($PUSH(&$frame)) {
            G_act = $NEWACTOR(gc_field_listsQ_Worker);
            $ConstructionEnter(((B_Actor)G_act));
            if ((void*)G_act->$class->__cleanup__ != (void*)B_ActorD___cleanup__) $InstallFinalizer(G_act, gc_field_listsQ_WorkerD_GCfinalizer);
            ((B_NoneType (*) ($WORD))((gc_field_listsQ_Worker)(G_act))->$class->__init__)(G_act);
            $ConstructionStartup(((B_Actor)G_act));
            $DROP();
        }
        else {
            B_BaseException N_construction_exception = $POP();
            $ConstructionAbort(N_construction_parent, N_construction_exception);
            $RAISE(N_construction_exception);
            __builtin_unreachable();
        }
    }
    $ConstructionEnd(N_construction_parent);
    return G_act;
}
gc_field_listsQ_Counter gc_field_listsQ_CounterG_newact (gc_field_listsQ_Worker w) {
    B_Actor N_construction_parent = $ConstructionBegin();
    gc_field_listsQ_Counter G_act;
    {
        struct JumpBuf $frame;
        if ($PUSH(&$frame)) {
            G_act = $NEWACTOR(gc_field_listsQ_Counter);
            $ConstructionEnter(((B_Actor)G_act));
            if ((void*)G_act->$class->__cleanup__ != (void*)B_ActorD___cleanup__) $InstallFinalizer(G_act, gc_field_listsQ_CounterD_GCfinalizer);
            ((B_NoneType (*) ($WORD, gc_field_listsQ_Worker))((gc_field_listsQ_Counter)(G_act))->$class->__init__)(G_act, w);
            $ConstructionStartup(((B_Actor)G_act));
            $DROP();
        }
        else {
            B_BaseException N_construction_exception = $POP();
            $ConstructionAbort(N_construction_parent, N_construction_exception);
            $RAISE(N_construction_exception);
            __builtin_unreachable();
        }
    }
    $ConstructionEnd(N_construction_parent);
    return G_act;
}
int gc_field_listsQ_done$ = 0;
void gc_field_listsQ___init__ () {
    if (gc_field_listsQ_done$) return;
    gc_field_listsQ_done$ = 1;
    gc_field_listsQ___ext_init__ ();
    {
        gc_field_listsQ_ScalarsG_methods.$name = "gc_field_listsQ_Scalars";
        ACTON_GC_DESCRIBE(&gc_field_listsQ_ScalarsG_methods, struct gc_field_listsQ_Scalars, gc_field_listsQ_ScalarsG_GCFIELDS);
        gc_field_listsQ_ScalarsG_methods.$superclass = ($SuperG_class)&B_valueG_methods;
        gc_field_listsQ_ScalarsG_methods.__get_attr__ = (B_value (*) (gc_field_listsQ_Scalars, B_str))gc_field_listsQ_ScalarsD___get_attr__;
        gc_field_listsQ_ScalarsG_methods.G_init = (B_NoneType (*) (gc_field_listsQ_Scalars))gc_field_listsQ_ScalarsG_init;
        gc_field_listsQ_ScalarsG_methods.__init__ = (B_NoneType (*) (gc_field_listsQ_Scalars, int64_t, B_str))gc_field_listsQ_ScalarsD___init__;
        gc_field_listsQ_ScalarsG_methods.__serialize__ = gc_field_listsQ_ScalarsD___serialize__;
        gc_field_listsQ_ScalarsG_methods.__deserialize__ = gc_field_listsQ_ScalarsD___deserialize__;
        $register(&gc_field_listsQ_ScalarsG_methods);
    }
    {
        gc_field_listsQ_FixedG_methods.$name = "gc_field_listsQ_Fixed";
        ACTON_GC_DESCRIBE(&gc_field_listsQ_FixedG_methods, struct gc_field_listsQ_Fixed, gc_field_listsQ_FixedG_GCFIELDS);
        gc_field_listsQ_FixedG_methods.$superclass = ($SuperG_class)&B_valueG_methods;
        gc_field_listsQ_FixedG_methods.__get_attr__ = (B_value (*) (gc_field_listsQ_Fixed, B_str))gc_field_listsQ_FixedD___get_attr__;
        gc_field_listsQ_FixedG_methods.G_init = (B_NoneType (*) (gc_field_listsQ_Fixed))gc_field_listsQ_FixedG_init;
        gc_field_listsQ_FixedG_methods.__init__ = (B_NoneType (*) (gc_field_listsQ_Fixed, B_str))gc_field_listsQ_FixedD___init__;
        gc_field_listsQ_FixedG_methods.__serialize__ = gc_field_listsQ_FixedD___serialize__;
        gc_field_listsQ_FixedG_methods.__deserialize__ = gc_field_listsQ_FixedD___deserialize__;
        $register(&gc_field_listsQ_FixedG_methods);
    }
    {
        gc_field_listsQ_OptionalsG_methods.$name = "gc_field_listsQ_Optionals";
        ACTON_GC_DESCRIBE(&gc_field_listsQ_OptionalsG_methods, struct gc_field_listsQ_Optionals, gc_field_listsQ_OptionalsG_GCFIELDS);
        gc_field_listsQ_OptionalsG_methods.$superclass = ($SuperG_class)&B_valueG_methods;
        gc_field_listsQ_OptionalsG_methods.__get_attr__ = (B_value (*) (gc_field_listsQ_Optionals, B_str))gc_field_listsQ_OptionalsD___get_attr__;
        gc_field_listsQ_OptionalsG_methods.G_init = (B_NoneType (*) (gc_field_listsQ_Optionals))gc_field_listsQ_OptionalsG_init;
        gc_field_listsQ_OptionalsG_methods.__init__ = (B_NoneType (*) (gc_field_listsQ_Optionals, B_str))gc_field_listsQ_OptionalsD___init__;
        gc_field_listsQ_OptionalsG_methods.__serialize__ = gc_field_listsQ_OptionalsD___serialize__;
        gc_field_listsQ_OptionalsG_methods.__deserialize__ = gc_field_listsQ_OptionalsD___deserialize__;
        $register(&gc_field_listsQ_OptionalsG_methods);
    }
    {
        gc_field_listsQ_PointG_methods.$name = "gc_field_listsQ_Point";
        ACTON_GC_DESCRIBE(&gc_field_listsQ_PointG_methods, struct gc_field_listsQ_Point, gc_field_listsQ_PointG_GCFIELDS);
        gc_field_listsQ_PointG_methods.$superclass = ($SuperG_class)&B_valueG_methods;
        gc_field_listsQ_PointG_methods.__get_attr__ = (B_value (*) (gc_field_listsQ_Point, B_str))gc_field_listsQ_PointD___get_attr__;
        gc_field_listsQ_PointG_methods.G_init = (B_NoneType (*) (gc_field_listsQ_Point))gc_field_listsQ_PointG_init;
        gc_field_listsQ_PointG_methods.__init__ = (B_NoneType (*) (gc_field_listsQ_Point, int64_t))gc_field_listsQ_PointD___init__;
        gc_field_listsQ_PointG_methods.__serialize__ = gc_field_listsQ_PointD___serialize__;
        gc_field_listsQ_PointG_methods.__deserialize__ = gc_field_listsQ_PointD___deserialize__;
        $register(&gc_field_listsQ_PointG_methods);
    }
    {
        gc_field_listsQ_HolderG_methods.$name = "gc_field_listsQ_Holder";
        ACTON_GC_DESCRIBE(&gc_field_listsQ_HolderG_methods, struct gc_field_listsQ_Holder, gc_field_listsQ_HolderG_GCFIELDS);
        gc_field_listsQ_HolderG_methods.$superclass = ($SuperG_class)&B_valueG_methods;
        gc_field_listsQ_HolderG_methods.__get_attr__ = (B_value (*) (gc_field_listsQ_Holder, B_str))gc_field_listsQ_HolderD___get_attr__;
        gc_field_listsQ_HolderG_methods.G_init = (B_NoneType (*) (gc_field_listsQ_Holder))gc_field_listsQ_HolderG_init;
        gc_field_listsQ_HolderG_methods.__init__ = (B_NoneType (*) (gc_field_listsQ_Holder, $WORD))gc_field_listsQ_HolderD___init__;
        gc_field_listsQ_HolderG_methods.__serialize__ = gc_field_listsQ_HolderD___serialize__;
        gc_field_listsQ_HolderG_methods.__deserialize__ = gc_field_listsQ_HolderD___deserialize__;
        $register(&gc_field_listsQ_HolderG_methods);
    }
    {
        gc_field_listsQ_IntHolderG_methods.$name = "gc_field_listsQ_IntHolder";
        ACTON_GC_DESCRIBE(&gc_field_listsQ_IntHolderG_methods, struct gc_field_listsQ_IntHolder, gc_field_listsQ_IntHolderG_GCFIELDS);
        gc_field_listsQ_IntHolderG_methods.$superclass = ($SuperG_class)&gc_field_listsQ_HolderG_methods;
        gc_field_listsQ_IntHolderG_methods.__get_attr__ = (B_value (*) (gc_field_listsQ_IntHolder, B_str))gc_field_listsQ_IntHolderD___get_attr__;
        gc_field_listsQ_IntHolderG_methods.G_init = (B_NoneType (*) (gc_field_listsQ_IntHolder))gc_field_listsQ_IntHolderG_init;
        gc_field_listsQ_IntHolderG_methods.__init__ = (B_NoneType (*) (gc_field_listsQ_IntHolder, int64_t, B_str))gc_field_listsQ_IntHolderD___init__;
        gc_field_listsQ_IntHolderG_methods.__serialize__ = gc_field_listsQ_IntHolderD___serialize__;
        gc_field_listsQ_IntHolderG_methods.__deserialize__ = gc_field_listsQ_IntHolderD___deserialize__;
        $register(&gc_field_listsQ_IntHolderG_methods);
    }
    {
        gc_field_listsQ_OptHolderG_methods.$name = "gc_field_listsQ_OptHolder";
        ACTON_GC_DESCRIBE(&gc_field_listsQ_OptHolderG_methods, struct gc_field_listsQ_OptHolder, gc_field_listsQ_OptHolderG_GCFIELDS);
        gc_field_listsQ_OptHolderG_methods.$superclass = ($SuperG_class)&gc_field_listsQ_HolderG_methods;
        gc_field_listsQ_OptHolderG_methods.__get_attr__ = (B_value (*) (gc_field_listsQ_OptHolder, B_str))gc_field_listsQ_OptHolderD___get_attr__;
        gc_field_listsQ_OptHolderG_methods.G_init = (B_NoneType (*) (gc_field_listsQ_OptHolder))gc_field_listsQ_OptHolderG_init;
        gc_field_listsQ_OptHolderG_methods.__init__ = (B_NoneType (*) (gc_field_listsQ_OptHolder, B_int))gc_field_listsQ_OptHolderD___init__;
        gc_field_listsQ_OptHolderG_methods.__serialize__ = gc_field_listsQ_OptHolderD___serialize__;
        gc_field_listsQ_OptHolderG_methods.__deserialize__ = gc_field_listsQ_OptHolderD___deserialize__;
        $register(&gc_field_listsQ_OptHolderG_methods);
    }
    {
        gc_field_listsQ_PairG_methods.$name = "gc_field_listsQ_Pair";
        ACTON_GC_DESCRIBE(&gc_field_listsQ_PairG_methods, struct gc_field_listsQ_Pair, gc_field_listsQ_PairG_GCFIELDS);
        gc_field_listsQ_PairG_methods.$superclass = ($SuperG_class)&B_valueG_methods;
        gc_field_listsQ_PairG_methods.__get_attr__ = (B_value (*) (gc_field_listsQ_Pair, B_str))gc_field_listsQ_PairD___get_attr__;
        gc_field_listsQ_PairG_methods.G_init = (B_NoneType (*) (gc_field_listsQ_Pair))gc_field_listsQ_PairG_init;
        gc_field_listsQ_PairG_methods.__init__ = (B_NoneType (*) (gc_field_listsQ_Pair, $WORD, $WORD))gc_field_listsQ_PairD___init__;
        gc_field_listsQ_PairG_methods.__serialize__ = gc_field_listsQ_PairD___serialize__;
        gc_field_listsQ_PairG_methods.__deserialize__ = gc_field_listsQ_PairD___deserialize__;
        $register(&gc_field_listsQ_PairG_methods);
    }
    {
        gc_field_listsQ_FlagsG_methods.$name = "gc_field_listsQ_Flags";
        ACTON_GC_DESCRIBE(&gc_field_listsQ_FlagsG_methods, struct gc_field_listsQ_Flags, gc_field_listsQ_FlagsG_GCFIELDS);
        gc_field_listsQ_FlagsG_methods.$superclass = ($SuperG_class)&gc_field_listsQ_PairG_methods;
        gc_field_listsQ_FlagsG_methods.__get_attr__ = (B_value (*) (gc_field_listsQ_Flags, B_str))gc_field_listsQ_FlagsD___get_attr__;
        gc_field_listsQ_FlagsG_methods.G_init = (B_NoneType (*) (gc_field_listsQ_Flags))gc_field_listsQ_FlagsG_init;
        gc_field_listsQ_FlagsG_methods.__init__ = (B_NoneType (*) (gc_field_listsQ_Flags))gc_field_listsQ_FlagsD___init__;
        gc_field_listsQ_FlagsG_methods.__serialize__ = gc_field_listsQ_FlagsD___serialize__;
        gc_field_listsQ_FlagsG_methods.__deserialize__ = gc_field_listsQ_FlagsD___deserialize__;
        $register(&gc_field_listsQ_FlagsG_methods);
    }
    {
        gc_field_listsQ_WideG_methods.$name = "gc_field_listsQ_Wide";
        ACTON_GC_DESCRIBE(&gc_field_listsQ_WideG_methods, struct gc_field_listsQ_Wide, gc_field_listsQ_WideG_GCFIELDS);
        gc_field_listsQ_WideG_methods.$superclass = ($SuperG_class)&B_valueG_methods;
        gc_field_listsQ_WideG_methods.__get_attr__ = (B_value (*) (gc_field_listsQ_Wide, B_str))gc_field_listsQ_WideD___get_attr__;
        gc_field_listsQ_WideG_methods.G_init = (B_NoneType (*) (gc_field_listsQ_Wide))gc_field_listsQ_WideG_init;
        gc_field_listsQ_WideG_methods.__init__ = (B_NoneType (*) (gc_field_listsQ_Wide, int64_t, B_str))gc_field_listsQ_WideD___init__;
        gc_field_listsQ_WideG_methods.__serialize__ = gc_field_listsQ_WideD___serialize__;
        gc_field_listsQ_WideG_methods.__deserialize__ = gc_field_listsQ_WideD___deserialize__;
        $register(&gc_field_listsQ_WideG_methods);
    }
    {
        gc_field_listsQ_SubOptionalsG_methods.$name = "gc_field_listsQ_SubOptionals";
        ACTON_GC_DESCRIBE(&gc_field_listsQ_SubOptionalsG_methods, struct gc_field_listsQ_SubOptionals, gc_field_listsQ_SubOptionalsG_GCFIELDS);
        gc_field_listsQ_SubOptionalsG_methods.$superclass = ($SuperG_class)&gc_field_listsQ_OptionalsG_methods;
        gc_field_listsQ_SubOptionalsG_methods.__get_attr__ = (B_value (*) (gc_field_listsQ_SubOptionals, B_str))gc_field_listsQ_SubOptionalsD___get_attr__;
        gc_field_listsQ_SubOptionalsG_methods.G_init = (B_NoneType (*) (gc_field_listsQ_SubOptionals))gc_field_listsQ_SubOptionalsG_init;
        gc_field_listsQ_SubOptionalsG_methods.__init__ = (B_NoneType (*) (gc_field_listsQ_SubOptionals, B_str))gc_field_listsQ_SubOptionalsD___init__;
        gc_field_listsQ_SubOptionalsG_methods.__serialize__ = gc_field_listsQ_SubOptionalsD___serialize__;
        gc_field_listsQ_SubOptionalsG_methods.__deserialize__ = gc_field_listsQ_SubOptionalsD___deserialize__;
        $register(&gc_field_listsQ_SubOptionalsG_methods);
    }
    {
        gc_field_listsQ_FaultG_methods.$name = "gc_field_listsQ_Fault";
        ACTON_GC_DESCRIBE(&gc_field_listsQ_FaultG_methods, struct gc_field_listsQ_Fault, gc_field_listsQ_FaultG_GCFIELDS);
        gc_field_listsQ_FaultG_methods.$superclass = ($SuperG_class)&B_ExceptionG_methods;
        gc_field_listsQ_FaultG_methods._name = (B_str (*) (gc_field_listsQ_Fault))B_BaseExceptionG_methods._name;
        gc_field_listsQ_FaultG_methods.__get_attr__ = (B_value (*) (gc_field_listsQ_Fault, B_str))gc_field_listsQ_FaultD___get_attr__;
        gc_field_listsQ_FaultG_methods.G_init = (B_NoneType (*) (gc_field_listsQ_Fault))gc_field_listsQ_FaultG_init;
        gc_field_listsQ_FaultG_methods.__init__ = (B_NoneType (*) (gc_field_listsQ_Fault, int64_t))gc_field_listsQ_FaultD___init__;
        gc_field_listsQ_FaultG_methods.__serialize__ = gc_field_listsQ_FaultD___serialize__;
        gc_field_listsQ_FaultG_methods.__deserialize__ = gc_field_listsQ_FaultD___deserialize__;
        $register(&gc_field_listsQ_FaultG_methods);
    }
    {
        gc_field_listsQ_NativeG_methods.$name = "gc_field_listsQ_Native";
        ACTON_GC_DESCRIBE(&gc_field_listsQ_NativeG_methods, struct gc_field_listsQ_Native, gc_field_listsQ_NativeG_GCFIELDS);
        gc_field_listsQ_NativeG_methods.$superclass = ($SuperG_class)&B_valueG_methods;
        gc_field_listsQ_NativeG_methods.__get_attr__ = (B_value (*) (gc_field_listsQ_Native, B_str))gc_field_listsQ_NativeD___get_attr__;
        gc_field_listsQ_NativeG_methods.G_init = (B_NoneType (*) (gc_field_listsQ_Native))gc_field_listsQ_NativeG_init;
        gc_field_listsQ_NativeG_methods.__init__ = (B_NoneType (*) (gc_field_listsQ_Native, int64_t))gc_field_listsQ_NativeD___init__;
        gc_field_listsQ_NativeG_methods.__serialize__ = gc_field_listsQ_NativeD___serialize__;
        gc_field_listsQ_NativeG_methods.__deserialize__ = gc_field_listsQ_NativeD___deserialize__;
        $register(&gc_field_listsQ_NativeG_methods);
    }
    {
        gc_field_listsQ_L_1pureG_methods.$name = "gc_field_listsQ_L_1pure";
        ACTON_GC_DESCRIBE(&gc_field_listsQ_L_1pureG_methods, struct gc_field_listsQ_L_1pure, gc_field_listsQ_L_1pureG_GCFIELDS);
        gc_field_listsQ_L_1pureG_methods.$superclass = ($SuperG_class)&$pureG_methods;
        gc_field_listsQ_L_1pureG_methods.__init__ = NULL;
        gc_field_listsQ_L_1pureG_methods.__call__ = ($R (*) (gc_field_listsQ_L_1pure, $Cont))gc_field_listsQ_V_1closure_adapter;
        gc_field_listsQ_L_1pureG_methods.__eval__ = (B_tuple (*) (gc_field_listsQ_L_1pure))gc_field_listsQ_L_1pureD___eval__;
        gc_field_listsQ_L_1pureG_methods.__serialize__ = gc_field_listsQ_L_1pureD___serialize__;
        gc_field_listsQ_L_1pureG_methods.__deserialize__ = gc_field_listsQ_L_1pureD___deserialize__;
        $register(&gc_field_listsQ_L_1pureG_methods);
    }
    {
        gc_field_listsQ_L_2procG_methods.$name = "gc_field_listsQ_L_2proc";
        ACTON_GC_DESCRIBE(&gc_field_listsQ_L_2procG_methods, struct gc_field_listsQ_L_2proc, gc_field_listsQ_L_2procG_GCFIELDS);
        gc_field_listsQ_L_2procG_methods.$superclass = ($SuperG_class)&$procG_methods;
        gc_field_listsQ_L_2procG_methods.__init__ = NULL;
        gc_field_listsQ_L_2procG_methods.__call__ = ($R (*) (gc_field_listsQ_L_2proc, $Cont))gc_field_listsQ_L_2procD___call__;
        gc_field_listsQ_L_2procG_methods.__serialize__ = gc_field_listsQ_L_2procD___serialize__;
        gc_field_listsQ_L_2procG_methods.__deserialize__ = gc_field_listsQ_L_2procD___deserialize__;
        $register(&gc_field_listsQ_L_2procG_methods);
    }
    {
        gc_field_listsQ_L_7ContG_methods.$name = "gc_field_listsQ_L_7Cont";
        ACTON_GC_DESCRIBE(&gc_field_listsQ_L_7ContG_methods, struct gc_field_listsQ_L_7Cont, gc_field_listsQ_L_7ContG_GCFIELDS);
        gc_field_listsQ_L_7ContG_methods.$superclass = ($SuperG_class)&$ContG_methods;
        gc_field_listsQ_L_7ContG_methods.__init__ = NULL;
        gc_field_listsQ_L_7ContG_methods.__call__ = ($R (*) (gc_field_listsQ_L_7Cont, B_NoneType))gc_field_listsQ_L_7ContD___call__;
        gc_field_listsQ_L_7ContG_methods.__serialize__ = gc_field_listsQ_L_7ContD___serialize__;
        gc_field_listsQ_L_7ContG_methods.__deserialize__ = gc_field_listsQ_L_7ContD___deserialize__;
        $register(&gc_field_listsQ_L_7ContG_methods);
    }
    {
        gc_field_listsQ_L_8ContG_methods.$name = "gc_field_listsQ_L_8Cont";
        ACTON_GC_DESCRIBE(&gc_field_listsQ_L_8ContG_methods, struct gc_field_listsQ_L_8Cont, gc_field_listsQ_L_8ContG_GCFIELDS);
        gc_field_listsQ_L_8ContG_methods.$superclass = ($SuperG_class)&$ContG_methods;
        gc_field_listsQ_L_8ContG_methods.__init__ = NULL;
        gc_field_listsQ_L_8ContG_methods.__call__ = ($R (*) (gc_field_listsQ_L_8Cont, B_int))gc_field_listsQ_L_8ContD___call__;
        gc_field_listsQ_L_8ContG_methods.__serialize__ = gc_field_listsQ_L_8ContD___serialize__;
        gc_field_listsQ_L_8ContG_methods.__deserialize__ = gc_field_listsQ_L_8ContD___deserialize__;
        $register(&gc_field_listsQ_L_8ContG_methods);
    }
    {
        gc_field_listsQ_L_9ContG_methods.$name = "gc_field_listsQ_L_9Cont";
        ACTON_GC_DESCRIBE(&gc_field_listsQ_L_9ContG_methods, struct gc_field_listsQ_L_9Cont, gc_field_listsQ_L_9ContG_GCFIELDS);
        gc_field_listsQ_L_9ContG_methods.$superclass = ($SuperG_class)&$ContG_methods;
        gc_field_listsQ_L_9ContG_methods.__init__ = NULL;
        gc_field_listsQ_L_9ContG_methods.__call__ = ($R (*) (gc_field_listsQ_L_9Cont, B_NoneType))gc_field_listsQ_L_9ContD___call__;
        gc_field_listsQ_L_9ContG_methods.__serialize__ = gc_field_listsQ_L_9ContD___serialize__;
        gc_field_listsQ_L_9ContG_methods.__deserialize__ = gc_field_listsQ_L_9ContD___deserialize__;
        $register(&gc_field_listsQ_L_9ContG_methods);
    }
    {
        gc_field_listsQ_L_10ContG_methods.$name = "gc_field_listsQ_L_10Cont";
        ACTON_GC_DESCRIBE(&gc_field_listsQ_L_10ContG_methods, struct gc_field_listsQ_L_10Cont, gc_field_listsQ_L_10ContG_GCFIELDS);
        gc_field_listsQ_L_10ContG_methods.$superclass = ($SuperG_class)&$ContG_methods;
        gc_field_listsQ_L_10ContG_methods.__init__ = NULL;
        gc_field_listsQ_L_10ContG_methods.__call__ = ($R (*) (gc_field_listsQ_L_10Cont, B_NoneType))gc_field_listsQ_L_10ContD___call__;
        gc_field_listsQ_L_10ContG_methods.__serialize__ = gc_field_listsQ_L_10ContD___serialize__;
        gc_field_listsQ_L_10ContG_methods.__deserialize__ = gc_field_listsQ_L_10ContD___deserialize__;
        $register(&gc_field_listsQ_L_10ContG_methods);
    }
    {
        gc_field_listsQ_L_11procG_methods.$name = "gc_field_listsQ_L_11proc";
        ACTON_GC_DESCRIBE(&gc_field_listsQ_L_11procG_methods, struct gc_field_listsQ_L_11proc, gc_field_listsQ_L_11procG_GCFIELDS);
        gc_field_listsQ_L_11procG_methods.$superclass = ($SuperG_class)&$procG_methods;
        gc_field_listsQ_L_11procG_methods.__init__ = NULL;
        gc_field_listsQ_L_11procG_methods.__call__ = ($R (*) (gc_field_listsQ_L_11proc, $Cont))gc_field_listsQ_L_11procD___call__;
        gc_field_listsQ_L_11procG_methods.__serialize__ = gc_field_listsQ_L_11procD___serialize__;
        gc_field_listsQ_L_11procG_methods.__deserialize__ = gc_field_listsQ_L_11procD___deserialize__;
        $register(&gc_field_listsQ_L_11procG_methods);
    }
    {
        gc_field_listsQ_WorkerG_methods.$name = "gc_field_listsQ_Worker";
        ACTON_GC_DESCRIBE(&gc_field_listsQ_WorkerG_methods, struct gc_field_listsQ_Worker, gc_field_listsQ_WorkerG_GCFIELDS);
        gc_field_listsQ_WorkerG_methods.$superclass = ($SuperG_class)&B_ActorG_methods;
        gc_field_listsQ_WorkerG_methods.__resume__ = (B_NoneType (*) (gc_field_listsQ_Worker))B_ActorG_methods.__resume__;
        gc_field_listsQ_WorkerG_methods.__cleanup__ = (B_NoneType (*) (gc_field_listsQ_Worker))B_ActorG_methods.__cleanup__;
        gc_field_listsQ_WorkerG_methods.__startup__ = (B_Msg (*) (gc_field_listsQ_Worker))B_ActorG_methods.__startup__;
        gc_field_listsQ_WorkerG_methods.__startup__G_local = ($R (*) (gc_field_listsQ_Worker, $Cont))B_ActorG_methods.__startup__G_local;
        gc_field_listsQ_WorkerG_methods.__init__ = (B_NoneType (*) (gc_field_listsQ_Worker))gc_field_listsQ_WorkerD___init__;
        gc_field_listsQ_WorkerG_methods.workG_local = ($R (*) (gc_field_listsQ_Worker, $Cont, int64_t))gc_field_listsQ_WorkerD_workG_local;
        gc_field_listsQ_WorkerG_methods.work = (B_Msg (*) (gc_field_listsQ_Worker, int64_t))gc_field_listsQ_WorkerD_work;
        gc_field_listsQ_WorkerG_methods.__serialize__ = gc_field_listsQ_WorkerD___serialize__;
        gc_field_listsQ_WorkerG_methods.__deserialize__ = gc_field_listsQ_WorkerD___deserialize__;
        $register(&gc_field_listsQ_WorkerG_methods);
    }
    {
        gc_field_listsQ_CounterG_methods.$name = "gc_field_listsQ_Counter";
        ACTON_GC_DESCRIBE(&gc_field_listsQ_CounterG_methods, struct gc_field_listsQ_Counter, gc_field_listsQ_CounterG_GCFIELDS);
        gc_field_listsQ_CounterG_methods.$superclass = ($SuperG_class)&B_ActorG_methods;
        gc_field_listsQ_CounterG_methods.__resume__ = (B_NoneType (*) (gc_field_listsQ_Counter))B_ActorG_methods.__resume__;
        gc_field_listsQ_CounterG_methods.__cleanup__ = (B_NoneType (*) (gc_field_listsQ_Counter))B_ActorG_methods.__cleanup__;
        gc_field_listsQ_CounterG_methods.__startup__ = (B_Msg (*) (gc_field_listsQ_Counter))B_ActorG_methods.__startup__;
        gc_field_listsQ_CounterG_methods.__startup__G_local = ($R (*) (gc_field_listsQ_Counter, $Cont))B_ActorG_methods.__startup__G_local;
        gc_field_listsQ_CounterG_methods.__init__ = (B_NoneType (*) (gc_field_listsQ_Counter, gc_field_listsQ_Worker))gc_field_listsQ_CounterD___init__;
        gc_field_listsQ_CounterG_methods.runG_local = ($R (*) (gc_field_listsQ_Counter, $Cont, int64_t))gc_field_listsQ_CounterD_runG_local;
        gc_field_listsQ_CounterG_methods.run = (B_Msg (*) (gc_field_listsQ_Counter, int64_t))gc_field_listsQ_CounterD_run;
        gc_field_listsQ_CounterG_methods.__serialize__ = gc_field_listsQ_CounterD___serialize__;
        gc_field_listsQ_CounterG_methods.__deserialize__ = gc_field_listsQ_CounterD___deserialize__;
        $register(&gc_field_listsQ_CounterG_methods);
    }
}