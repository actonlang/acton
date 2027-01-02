/* Acton impl hash: test-hash */
#include "rts/common.h"
#include "out/types/lines.h"
static const struct B_str linesQ_str$0 = {&B_strG_methods, 3, 3, (unsigned char *)"Apa"};
static const struct B_str linesQ_str$1 = {&B_strG_methods, 6, 6, (unsigned char *)"myproc"};
static const struct B_str linesQ_str$2 = {&B_strG_methods, 3, 3, (unsigned char *)"r ="};
static const struct B_str linesQ_str$3 = {&B_strG_methods, 4, 4, (unsigned char *)"main"};
static const struct B_str linesQ_str$4 = {&B_strG_methods, 9, 9, (unsigned char *)"if branch"};
static const struct B_str linesQ_str$5 = {&B_strG_methods, 9, 9, (unsigned char *)"nested if"};
static const struct B_str linesQ_str$6 = {&B_strG_methods, 11, 11, (unsigned char *)"nested elif"};
static const struct B_str linesQ_str$7 = {&B_strG_methods, 11, 11, (unsigned char *)"nested else"};
static const struct B_str linesQ_str$8 = {&B_strG_methods, 10, 10, (unsigned char *)"outer elif"};
static const struct B_str linesQ_str$9 = {&B_strG_methods, 10, 10, (unsigned char *)"outer else"};
static const struct B_str linesQ_str$10 = {&B_strG_methods, 10, 10, (unsigned char *)"while else"};
static const struct B_str linesQ_str$11 = {&B_strG_methods, 13, 13, (unsigned char *)"continue path"};
static const struct B_str linesQ_str$12 = {&B_strG_methods, 10, 10, (unsigned char *)"break path"};
static const struct B_str linesQ_str$13 = {&B_strG_methods, 9, 9, (unsigned char *)"loop body"};
static const struct B_str linesQ_str$14 = {&B_strG_methods, 5, 5, (unsigned char *)"for j"};
static const struct B_str linesQ_str$15 = {&B_strG_methods, 4, 4, (unsigned char *)"boom"};
static const struct B_str linesQ_str$16 = {&B_strG_methods, 9, 9, (unsigned char *)"unreached"};
static const struct B_str linesQ_str$17 = {&B_strG_methods, 6, 6, (unsigned char *)"caught"};
static const struct B_str linesQ_str$18 = {&B_strG_methods, 10, 10, (unsigned char *)"ValueError"};
static const struct B_str linesQ_str$19 = {&B_strG_methods, 7, 7, (unsigned char *)"finally"};
static const struct B_str linesQ_str$20 = {&B_strG_methods, 5, 5, (unsigned char *)"setup"};
static const struct B_str linesQ_str$21 = {&B_strG_methods, 7, 7, (unsigned char *)"compute"};
static const struct B_str linesQ_str$22 = {&B_strG_methods, 6, 6, (unsigned char *)"notice"};
static const struct B_str linesQ_str$23 = {&B_strG_methods, 8, 8, (unsigned char *)"callback"};
static const struct B_str linesQ_str$24 = {&B_strG_methods, 4, 4, (unsigned char *)"Bepa"};
static const struct B_str linesQ_str$25 = {&B_strG_methods, 5, 5, (unsigned char *)"-----"};
struct linesQ_L_9proc;
struct linesQ_L_11proc;
struct linesQ_L_19proc;
struct linesQ_L_20action;
typedef struct $Cont_R2 *linesQ_L_2Cont;
typedef struct $Cont_R2 *linesQ_L_4Cont;
typedef struct $Action_R1 *linesQ_L_6action;
typedef struct $Proc0_R2 *linesQ_L_7proc;
typedef struct $Proc0_R2 *linesQ_L_8proc;
typedef struct linesQ_L_9proc *linesQ_L_9proc;
typedef struct $Proc0_R1 *linesQ_L_10proc;
typedef struct linesQ_L_11proc *linesQ_L_11proc;
typedef struct $Proc0_R1 *linesQ_L_12proc;
typedef struct $Action_R1 *linesQ_L_15action;
typedef struct $Action_R1 *linesQ_L_17action;
typedef struct linesQ_L_19proc *linesQ_L_19proc;
typedef struct linesQ_L_20action *linesQ_L_20action;
typedef struct $Proc0_R2 *linesQ_L_21proc;
typedef struct $Cont_R1 *linesQ_L_24Cont;
typedef struct $Cont_R8 *linesQ_L_25Cont;
typedef struct $Proc0_R1 *linesQ_L_26proc;
$R linesQ_L_1C_2cont ($action, $Cont, int64_t);
$R linesQ_L_3C_4cont (B_Show, $Cont, B_NoneType);
struct linesQ_L_9procG_class {
    char *$name;
    GC_word $GCdescr;
    int $class_id;
    $SuperG_class $superclass;
    B_NoneType (*__init__) (linesQ_L_9proc, linesQ_Apa, int64_t);
    void (*__serialize__) (linesQ_L_9proc, $Serial$state);
    linesQ_L_9proc (*__deserialize__) (linesQ_L_9proc, $Serial$state);
    $R (*__call__) (linesQ_L_9proc, $Cont);
};
struct linesQ_L_9proc {
    struct linesQ_L_9procG_class *$class;
    linesQ_Apa self;
    int64_t i;
};
#define linesQ_L_9procG_GCFIELDS($F, $X) \
    $F(struct linesQ_L_9proc, self, $X) \
    $F(struct linesQ_L_9proc, i, $X)
#define linesQ_L_9procG_GCKIND ACTON_GC_KIND(struct linesQ_L_9proc, linesQ_L_9procG_GCFIELDS)
struct linesQ_L_11procG_class {
    char *$name;
    GC_word $GCdescr;
    int $class_id;
    $SuperG_class $superclass;
    B_NoneType (*__init__) (linesQ_L_11proc, linesQ_Bepa, int64_t);
    void (*__serialize__) (linesQ_L_11proc, $Serial$state);
    linesQ_L_11proc (*__deserialize__) (linesQ_L_11proc, $Serial$state);
    $R (*__call__) (linesQ_L_11proc, $Cont);
};
struct linesQ_L_11proc {
    struct linesQ_L_11procG_class *$class;
    linesQ_Bepa self;
    int64_t i;
};
#define linesQ_L_11procG_GCFIELDS($F, $X) \
    $F(struct linesQ_L_11proc, self, $X) \
    $F(struct linesQ_L_11proc, i, $X)
#define linesQ_L_11procG_GCKIND ACTON_GC_KIND(struct linesQ_L_11proc, linesQ_L_11procG_GCFIELDS)
$R linesQ_L_13myproc (B_Show, linesQ_main, $Cont, int64_t);
struct linesQ_L_19procG_class {
    char *$name;
    GC_word $GCdescr;
    int $class_id;
    $SuperG_class $superclass;
    B_NoneType (*__init__) (linesQ_L_19proc, int64_t, B_Show, linesQ_main);
    void (*__serialize__) (linesQ_L_19proc, $Serial$state);
    linesQ_L_19proc (*__deserialize__) (linesQ_L_19proc, $Serial$state);
    $R (*__call__) (linesQ_L_19proc, $Cont);
};
struct linesQ_L_19proc {
    struct linesQ_L_19procG_class *$class;
    B_Show W_Apa_741;
    linesQ_main self;
    int64_t G_1;
};
#define linesQ_L_19procG_GCFIELDS($F, $X) \
    $F(struct linesQ_L_19proc, W_Apa_741, $X) \
    $F(struct linesQ_L_19proc, self, $X) \
    $F(struct linesQ_L_19proc, G_1, $X)
#define linesQ_L_19procG_GCKIND ACTON_GC_KIND(struct linesQ_L_19proc, linesQ_L_19procG_GCFIELDS)
struct linesQ_L_20actionG_class {
    char *$name;
    GC_word $GCdescr;
    int $class_id;
    $SuperG_class $superclass;
    B_NoneType (*__init__) (linesQ_L_20action, B_Show, linesQ_main);
    void (*__serialize__) (linesQ_L_20action, $Serial$state);
    linesQ_L_20action (*__deserialize__) (linesQ_L_20action, $Serial$state);
    B_Msg (*__asyn__) (linesQ_L_20action, B_int);
};
struct linesQ_L_20action {
    struct linesQ_L_20actionG_class *$class;
    B_Show W_Apa_741;
    linesQ_main self;
};
#define linesQ_L_20actionG_GCFIELDS($F, $X) \
    $F(struct linesQ_L_20action, W_Apa_741, $X) \
    $F(struct linesQ_L_20action, self, $X)
#define linesQ_L_20actionG_GCKIND ACTON_GC_KIND(struct linesQ_L_20action, linesQ_L_20actionG_GCFIELDS)
$R linesQ_L_22nop ($Cont);
$R linesQ_L_23C_8cont ($Cont, B_NoneType);
$R linesQ_L_18C_6cont (B_Show, linesQ_Apa, linesQ_main, B_Show, B_Iterable, B_Show, B_Number, $Cont, int64_t);
extern struct $ContClass linesQ_L_2ContG_methods;
$R linesQ_L_2ContD___call__($Cont $closure, $WORD $result);
$Cont linesQ_L_2ContD___deserialize__($Cont self, $Serial$state state);
extern struct $ContClass linesQ_L_4ContG_methods;
$R linesQ_L_4ContD___call__($Cont $closure, $WORD $result);
$Cont linesQ_L_4ContD___deserialize__($Cont self, $Serial$state state);
extern struct $Action1G_class linesQ_L_6actionG_methods;
B_Msg linesQ_L_6actionD___asyn__($action $closure, $WORD $arg1);
$action linesQ_L_6actionD___deserialize__($action self, $Serial$state state);
extern struct $Proc0Class linesQ_L_7procG_methods;
$R linesQ_L_7procD___call__($proc $closure, $Cont $continuation);
$proc linesQ_L_7procD___deserialize__($proc self, $Serial$state state);
extern struct $Proc0Class linesQ_L_8procG_methods;
$R linesQ_L_8procD___call__($proc $closure, $Cont $continuation);
$proc linesQ_L_8procD___deserialize__($proc self, $Serial$state state);
extern struct linesQ_L_9procG_class linesQ_L_9procG_methods;
linesQ_L_9proc linesQ_L_9procG_new(linesQ_Apa, int64_t);
$R linesQ_L_9procD___call__(linesQ_L_9proc L_self, $Cont C_cont);
extern struct $Proc0Class linesQ_L_10procG_methods;
$R linesQ_L_10procD___call__($proc $closure, $Cont $continuation);
$proc linesQ_L_10procD___deserialize__($proc self, $Serial$state state);
extern struct linesQ_L_11procG_class linesQ_L_11procG_methods;
linesQ_L_11proc linesQ_L_11procG_new(linesQ_Bepa, int64_t);
$R linesQ_L_11procD___call__(linesQ_L_11proc L_self, $Cont C_cont);
extern struct $Proc0Class linesQ_L_12procG_methods;
$R linesQ_L_12procD___call__($proc $closure, $Cont $continuation);
$proc linesQ_L_12procD___deserialize__($proc self, $Serial$state state);
extern struct $Action1G_class linesQ_L_15actionG_methods;
B_Msg linesQ_L_15actionD___asyn__($action $closure, $WORD $arg1);
$action linesQ_L_15actionD___deserialize__($action self, $Serial$state state);
extern struct $Action1G_class linesQ_L_17actionG_methods;
B_Msg linesQ_L_17actionD___asyn__($action $closure, $WORD $arg1);
$action linesQ_L_17actionD___deserialize__($action self, $Serial$state state);
extern struct linesQ_L_19procG_class linesQ_L_19procG_methods;
linesQ_L_19proc linesQ_L_19procG_new(int64_t, B_Show, linesQ_main);
$R linesQ_L_19procD___call__(linesQ_L_19proc L_self, $Cont C_cont);
extern struct linesQ_L_20actionG_class linesQ_L_20actionG_methods;
linesQ_L_20action linesQ_L_20actionG_new(B_Show, linesQ_main);
B_Msg linesQ_L_20actionD___asyn__(linesQ_L_20action L_self, B_int G_1);
extern struct $Proc0Class linesQ_L_21procG_methods;
$R linesQ_L_21procD___call__($proc $closure, $Cont $continuation);
$proc linesQ_L_21procD___deserialize__($proc self, $Serial$state state);
extern struct $ContClass linesQ_L_24ContG_methods;
$R linesQ_L_24ContD___call__($Cont $closure, $WORD $result);
$Cont linesQ_L_24ContD___deserialize__($Cont self, $Serial$state state);
extern struct $ContClass linesQ_L_25ContG_methods;
$R linesQ_L_25ContD___call__($Cont $closure, $WORD $result);
$Cont linesQ_L_25ContD___deserialize__($Cont self, $Serial$state state);
extern struct $Proc0Class linesQ_L_26procG_methods;
$R linesQ_L_26procD___call__($proc $closure, $Cont $continuation);
$proc linesQ_L_26procD___deserialize__($proc self, $Serial$state state);
extern B_ShowD_str linesQ_W_581module;
extern $ShowTuple linesQ_W_582module;
extern $ShowTuple linesQ_W_731module;
extern B_ShowD_int linesQ_W_1module;
extern B_Show linesQ_W_Apa_1133;
extern $ShowTuple linesQ_W_678module;
ACTON_GC_CHECK_FIELDS(struct linesQ_L_9proc, linesQ_L_9procG_GCFIELDS, 1);
ACTON_GC_CHECK_FIELDS(struct linesQ_L_11proc, linesQ_L_11procG_GCFIELDS, 1);
ACTON_GC_CHECK_FIELDS(struct linesQ_L_19proc, linesQ_L_19procG_GCFIELDS, 1);
ACTON_GC_CHECK_FIELDS(struct linesQ_L_20action, linesQ_L_20actionG_GCFIELDS, 1);
ACTON_GC_CHECK_FIELDS(struct linesQ_Apa, linesQ_ApaG_GCFIELDS, 1);
ACTON_GC_CHECK_PARENT(struct linesQ_Apa, B_ActorG_GCFIELDS, apa);
ACTON_GC_CHECK_FIELDS(struct linesQ_Bepa, linesQ_BepaG_GCFIELDS, 1);
ACTON_GC_CHECK_FIELDS(struct linesQ_main, linesQ_mainG_GCFIELDS, 1);
ACTON_GC_CHECK_PARENT(struct linesQ_main, B_ActorG_GCFIELDS, mainD_linesD_envG_capture);
B_ShowD_str linesQ_W_581module;
$ShowTuple linesQ_W_582module;
$ShowTuple linesQ_W_731module;
B_ShowD_int linesQ_W_1module;
B_Show linesQ_W_Apa_1133;
$ShowTuple linesQ_W_678module;
#line 9 "test/src/lines.act"
$R linesQ_L_1C_2cont ($action cb, $Cont C_cont, int64_t C_3res) {
    #line 9 "test/src/lines.act"
    int64_t C_1pre = C_3res;
    #line 9 "test/src/lines.act"
    int64_t v = C_1pre;
    #line 10 "test/src/lines.act"
    B_Msg m = ((B_Msg)((B_Msg (*) ($WORD, B_int))(($action)(cb))->$class->__asyn__)(cb, toB_int(2LL)));
    #line 11 "test/src/lines.act"
    int64_t N_1tmp = (((int64_t)(v * 10LL)));
    #line 11 "test/src/lines.act"
    return $R_CONT(C_cont, toB_int(N_1tmp));
}
$R linesQ_L_2ContD___call__($Cont $closure, $WORD $result) {
    linesQ_L_2Cont L_self = (linesQ_L_2Cont)$closure;
    B_int G_1 = (B_int)$result;
    $action cb = ($action)(((linesQ_L_2Cont)(L_self))->ref0);
    $Cont C_cont = ($Cont)(((linesQ_L_2Cont)(L_self))->ref1);
    return linesQ_L_1C_2cont(cb, C_cont, ((B_int)G_1)->val);
}
$Cont linesQ_L_2ContD___deserialize__($Cont self, $Serial$state state) {
    return $cont_restore(&linesQ_L_2ContG_methods, self, state);
}
struct $ContClass linesQ_L_2ContG_methods;
#line 19 "test/src/lines.act"
$R linesQ_L_3C_4cont (B_Show W_Apa_210, $Cont C_cont, B_NoneType C_5res) {
    #line 20 "test/src/lines.act"
    int64_t z = 1LL;
    #line 21 "test/src/lines.act"
    ((B_NoneType (*) (B_Show, B_tuple, B_str, B_str, bool, bool))B_print)(W_Apa_210, $NEWTUPLE(1, ((B_str)&linesQ_str$0)), (&ascii_char_strs[32]), (&ascii_char_strs[10]), false, false);
    return $R_CONT(C_cont, B_None);
}
$R linesQ_L_4ContD___call__($Cont $closure, $WORD $result) {
    linesQ_L_4Cont L_self = (linesQ_L_4Cont)$closure;
    B_NoneType G_1 = (B_NoneType)$result;
    B_Show W_Apa_210 = (B_Show)(((linesQ_L_4Cont)(L_self))->ref0);
    $Cont C_cont = ($Cont)(((linesQ_L_4Cont)(L_self))->ref1);
    return linesQ_L_3C_4cont(W_Apa_210, C_cont, G_1);
}
$Cont linesQ_L_4ContD___deserialize__($Cont self, $Serial$state state) {
    return $cont_restore(&linesQ_L_4ContG_methods, self, state);
}
struct $ContClass linesQ_L_4ContG_methods;
B_Msg linesQ_L_6actionD___asyn__($action $closure, $WORD $arg1) {
    linesQ_L_6action L_self = (linesQ_L_6action)$closure;
    B_int G_1 = (B_int)$arg1;
    linesQ_Apa L_5obj = (linesQ_Apa)(((linesQ_L_6action)(L_self))->ref0);
    return ((B_Msg)((B_Msg (*) ($WORD, int64_t))((linesQ_Apa)(L_5obj))->$class->notice)(L_5obj, ((B_int)G_1)->val));
}
$action linesQ_L_6actionD___deserialize__($action self, $Serial$state state) {
    return $action_r1_restore(&linesQ_L_6actionG_methods, self, state);
}
struct $Action1G_class linesQ_L_6actionG_methods;
$R linesQ_L_7procD___call__($proc $closure, $Cont $continuation) {
    linesQ_L_7proc L_self = (linesQ_L_7proc)$closure;
    $Cont C_cont = ($Cont)$continuation;
    linesQ_Apa self = (linesQ_Apa)(((linesQ_L_7proc)(L_self))->ref0);
    $action cb = ($action)(((linesQ_L_7proc)(L_self))->ref1);
    return (($R (*) ($WORD, $Cont, $action))((linesQ_Apa)(self))->$class->setupG_local)(self, C_cont, cb);
}
$proc linesQ_L_7procD___deserialize__($proc self, $Serial$state state) {
    return $proc0_restore(&linesQ_L_7procG_methods, self, state);
}
struct $Proc0Class linesQ_L_7procG_methods;
$R linesQ_L_8procD___call__($proc $closure, $Cont $continuation) {
    linesQ_L_8proc L_self = (linesQ_L_8proc)$closure;
    $Cont C_cont = ($Cont)$continuation;
    linesQ_Apa self = (linesQ_Apa)(((linesQ_L_8proc)(L_self))->ref0);
    $action cb = ($action)(((linesQ_L_8proc)(L_self))->ref1);
    return (($R (*) ($WORD, $Cont, $action))((linesQ_Apa)(self))->$class->computeG_local)(self, C_cont, cb);
}
$proc linesQ_L_8procD___deserialize__($proc self, $Serial$state state) {
    return $proc0_restore(&linesQ_L_8procG_methods, self, state);
}
struct $Proc0Class linesQ_L_8procG_methods;
$R linesQ_L_9procD___call__ (linesQ_L_9proc L_self, $Cont C_cont) {
    linesQ_Apa self = ((linesQ_L_9proc)(L_self))->self;
    int64_t i = ((int64_t)((linesQ_L_9proc)(L_self))->i);
    return (($R (*) ($WORD, $Cont, int64_t))((linesQ_Apa)(self))->$class->noticeG_local)(self, C_cont, i);
}
static const struct $ClosureField linesQ_L_9procD_fields[] = {
    {offsetof(struct linesQ_L_9proc, self), sizeof(((linesQ_L_9proc)0)->self), $CLOSURE_REF},
    {offsetof(struct linesQ_L_9proc, i), sizeof(((linesQ_L_9proc)0)->i), I64_ID},
};
static const struct $ClosureLayout linesQ_L_9procD_layout = {
    sizeof(struct linesQ_L_9proc), ($SerializableG_class)&linesQ_L_9procG_methods, linesQ_L_9procG_GCKIND, 2, linesQ_L_9procD_fields
};
void linesQ_L_9procD___serialize__(linesQ_L_9proc self, $Serial$state state) {
    $closure_serialize(self, &linesQ_L_9procD_layout, state);
}
linesQ_L_9proc linesQ_L_9procD___deserialize__(linesQ_L_9proc self, $Serial$state state) {
    return $closure_deserialize(self, &linesQ_L_9procD_layout, state);
}
linesQ_L_9proc linesQ_L_9procG_new(linesQ_Apa G_1, int64_t G_2) {
    linesQ_L_9proc $tmp = acton_new(sizeof(struct linesQ_L_9proc), &linesQ_L_9procG_methods, linesQ_L_9procG_GCKIND);
    $tmp->self = G_1;
    $tmp->i = G_2;
    return $tmp;
}
struct linesQ_L_9procG_class linesQ_L_9procG_methods;
$R linesQ_L_10procD___call__($proc $closure, $Cont $continuation) {
    linesQ_L_10proc L_self = (linesQ_L_10proc)$closure;
    $Cont C_cont = ($Cont)$continuation;
    linesQ_Apa self = (linesQ_Apa)(((linesQ_L_10proc)(L_self))->ref0);
    return (($R (*) ($WORD, $Cont))((linesQ_Apa)(self))->$class->__startup__G_local)(self, C_cont);
}
$proc linesQ_L_10procD___deserialize__($proc self, $Serial$state state) {
    return $proc0_restore(&linesQ_L_10procG_methods, self, state);
}
struct $Proc0Class linesQ_L_10procG_methods;
$R linesQ_L_11procD___call__ (linesQ_L_11proc L_self, $Cont C_cont) {
    linesQ_Bepa self = ((linesQ_L_11proc)(L_self))->self;
    int64_t i = ((int64_t)((linesQ_L_11proc)(L_self))->i);
    return (($R (*) ($WORD, $Cont, int64_t))((linesQ_Bepa)(self))->$class->callbackG_local)(self, C_cont, i);
}
_Static_assert($CLOSURE_FIELD_EQ(linesQ_L_11proc, self, linesQ_L_9proc, self) && $CLOSURE_FIELD_EQ(linesQ_L_11proc, i, linesQ_L_9proc, i), "Closure capture layout mismatch");
static const struct $ClosureLayout linesQ_L_11procD_layout = {
    sizeof(struct linesQ_L_11proc), ($SerializableG_class)&linesQ_L_11procG_methods, linesQ_L_11procG_GCKIND, 2, linesQ_L_9procD_fields
};
void linesQ_L_11procD___serialize__(linesQ_L_11proc self, $Serial$state state) {
    $closure_serialize(self, &linesQ_L_11procD_layout, state);
}
linesQ_L_11proc linesQ_L_11procD___deserialize__(linesQ_L_11proc self, $Serial$state state) {
    return $closure_deserialize(self, &linesQ_L_11procD_layout, state);
}
linesQ_L_11proc linesQ_L_11procG_new(linesQ_Bepa G_1, int64_t G_2) {
    linesQ_L_11proc $tmp = acton_new(sizeof(struct linesQ_L_11proc), &linesQ_L_11procG_methods, linesQ_L_11procG_GCKIND);
    $tmp->self = G_1;
    $tmp->i = G_2;
    return $tmp;
}
struct linesQ_L_11procG_class linesQ_L_11procG_methods;
$R linesQ_L_12procD___call__($proc $closure, $Cont $continuation) {
    linesQ_L_12proc L_self = (linesQ_L_12proc)$closure;
    $Cont C_cont = ($Cont)$continuation;
    linesQ_Bepa self = (linesQ_Bepa)(((linesQ_L_12proc)(L_self))->ref0);
    return (($R (*) ($WORD, $Cont))((linesQ_Bepa)(self))->$class->__startup__G_local)(self, C_cont);
}
$proc linesQ_L_12procD___deserialize__($proc self, $Serial$state state) {
    return $proc0_restore(&linesQ_L_12procG_methods, self, state);
}
struct $Proc0Class linesQ_L_12procG_methods;
#line 33 "test/src/lines.act"
$R linesQ_L_13myproc (B_Show W_Apa_741, linesQ_main self, $Cont C_cont, int64_t i) {
    #line 34 "test/src/lines.act"
    ((B_NoneType (*) (B_Show, B_tuple, B_str, B_str, bool, bool))B_print)(W_Apa_741, $NEWTUPLE(2, ((B_str)&linesQ_str$1), toB_int(i)), (&ascii_char_strs[32]), (&ascii_char_strs[10]), false, false);
    #line 35 "test/src/lines.act"
    if (i == 2LL) {
        #line 36 "test/src/lines.act"
        ((B_Msg (*) ($WORD, int64_t))((B_Env)(((linesQ_main)(self))->mainD_linesD_envG_capture))->$class->exit)(((linesQ_main)(self))->mainD_linesD_envG_capture, 0LL);
    }
    #line 37 "test/src/lines.act"
    return $R_CONT(C_cont, toB_int(i));
}
B_Msg linesQ_L_15actionD___asyn__($action $closure, $WORD $arg1) {
    linesQ_L_15action L_self = (linesQ_L_15action)$closure;
    B_int G_1 = (B_int)$arg1;
    linesQ_Apa L_14obj = (linesQ_Apa)(((linesQ_L_15action)(L_self))->ref0);
    return ((B_Msg)((B_Msg (*) ($WORD, int64_t))((linesQ_Apa)(L_14obj))->$class->notice)(L_14obj, ((B_int)G_1)->val));
}
$action linesQ_L_15actionD___deserialize__($action self, $Serial$state state) {
    return $action_r1_restore(&linesQ_L_15actionG_methods, self, state);
}
struct $Action1G_class linesQ_L_15actionG_methods;
B_Msg linesQ_L_17actionD___asyn__($action $closure, $WORD $arg1) {
    linesQ_L_17action L_self = (linesQ_L_17action)$closure;
    B_int G_1 = (B_int)$arg1;
    linesQ_Bepa L_16obj = (linesQ_Bepa)(((linesQ_L_17action)(L_self))->ref0);
    return ((B_Msg)((B_Msg (*) ($WORD, int64_t))((linesQ_Bepa)(L_16obj))->$class->callback)(L_16obj, ((B_int)G_1)->val));
}
$action linesQ_L_17actionD___deserialize__($action self, $Serial$state state) {
    return $action_r1_restore(&linesQ_L_17actionG_methods, self, state);
}
struct $Action1G_class linesQ_L_17actionG_methods;
$R linesQ_L_19procD___call__ (linesQ_L_19proc L_self, $Cont C_cont) {
    int64_t G_1 = ((int64_t)((linesQ_L_19proc)(L_self))->G_1);
    B_Show W_Apa_741 = ((linesQ_L_19proc)(L_self))->W_Apa_741;
    linesQ_main self = ((linesQ_L_19proc)(L_self))->self;
    return linesQ_L_13myproc(W_Apa_741, self, C_cont, G_1);
}
static const struct $ClosureField linesQ_L_19procD_fields[] = {
    {offsetof(struct linesQ_L_19proc, G_1), sizeof(((linesQ_L_19proc)0)->G_1), I64_ID},
    {offsetof(struct linesQ_L_19proc, W_Apa_741), sizeof(((linesQ_L_19proc)0)->W_Apa_741), $CLOSURE_REF},
    {offsetof(struct linesQ_L_19proc, self), sizeof(((linesQ_L_19proc)0)->self), $CLOSURE_REF},
};
static const struct $ClosureLayout linesQ_L_19procD_layout = {
    sizeof(struct linesQ_L_19proc), ($SerializableG_class)&linesQ_L_19procG_methods, linesQ_L_19procG_GCKIND, 3, linesQ_L_19procD_fields
};
void linesQ_L_19procD___serialize__(linesQ_L_19proc self, $Serial$state state) {
    $closure_serialize(self, &linesQ_L_19procD_layout, state);
}
linesQ_L_19proc linesQ_L_19procD___deserialize__(linesQ_L_19proc self, $Serial$state state) {
    return $closure_deserialize(self, &linesQ_L_19procD_layout, state);
}
linesQ_L_19proc linesQ_L_19procG_new(int64_t G_1, B_Show G_2, linesQ_main G_3) {
    linesQ_L_19proc $tmp = acton_new(sizeof(struct linesQ_L_19proc), &linesQ_L_19procG_methods, linesQ_L_19procG_GCKIND);
    $tmp->G_1 = G_1;
    $tmp->W_Apa_741 = G_2;
    $tmp->self = G_3;
    return $tmp;
}
struct linesQ_L_19procG_class linesQ_L_19procG_methods;
B_Msg linesQ_L_20actionD___asyn__ (linesQ_L_20action L_self, B_int G_1) {
    B_Show W_Apa_741 = ((linesQ_L_20action)(L_self))->W_Apa_741;
    linesQ_main self = ((linesQ_L_20action)(L_self))->self;
    return ((B_Msg)$ASYNC(((B_Actor)self), (($Cont)linesQ_L_19procG_new(((B_int)G_1)->val, W_Apa_741, self))));
}
static const struct $ClosureField linesQ_L_20actionD_fields[] = {
    {offsetof(struct linesQ_L_20action, W_Apa_741), sizeof(((linesQ_L_20action)0)->W_Apa_741), $CLOSURE_REF},
    {offsetof(struct linesQ_L_20action, self), sizeof(((linesQ_L_20action)0)->self), $CLOSURE_REF},
};
static const struct $ClosureLayout linesQ_L_20actionD_layout = {
    sizeof(struct linesQ_L_20action), ($SerializableG_class)&linesQ_L_20actionG_methods, linesQ_L_20actionG_GCKIND, 2, linesQ_L_20actionD_fields
};
void linesQ_L_20actionD___serialize__(linesQ_L_20action self, $Serial$state state) {
    $closure_serialize(self, &linesQ_L_20actionD_layout, state);
}
linesQ_L_20action linesQ_L_20actionD___deserialize__(linesQ_L_20action self, $Serial$state state) {
    return $closure_deserialize(self, &linesQ_L_20actionD_layout, state);
}
linesQ_L_20action linesQ_L_20actionG_new(B_Show G_1, linesQ_main G_2) {
    linesQ_L_20action $tmp = acton_new(sizeof(struct linesQ_L_20action), &linesQ_L_20actionG_methods, linesQ_L_20actionG_GCKIND);
    $tmp->W_Apa_741 = G_1;
    $tmp->self = G_2;
    return $tmp;
}
struct linesQ_L_20actionG_class linesQ_L_20actionG_methods;
$R linesQ_L_21procD___call__($proc $closure, $Cont $continuation) {
    linesQ_L_21proc L_self = (linesQ_L_21proc)$closure;
    $Cont C_cont = ($Cont)$continuation;
    B_Show W_Apa_741 = (B_Show)(((linesQ_L_21proc)(L_self))->ref0);
    linesQ_main self = (linesQ_main)(((linesQ_L_21proc)(L_self))->ref1);
    return linesQ_L_13myproc(W_Apa_741, self, C_cont, 0LL);
}
$proc linesQ_L_21procD___deserialize__($proc self, $Serial$state state) {
    return $proc0_restore(&linesQ_L_21procG_methods, self, state);
}
struct $Proc0Class linesQ_L_21procG_methods;
#line 97 "test/src/lines.act"
$R linesQ_L_22nop ($Cont C_cont) {
    #line 98 "test/src/lines.act"
    #line 99 "test/src/lines.act"
    return $R_CONT(C_cont, B_None);
}
#line 100 "test/src/lines.act"
$R linesQ_L_23C_8cont ($Cont C_cont, B_NoneType C_9res) {
    return $R_CONT(C_cont, B_None);
}
$R linesQ_L_24ContD___call__($Cont $closure, $WORD $result) {
    linesQ_L_24Cont L_self = (linesQ_L_24Cont)$closure;
    B_NoneType G_1 = (B_NoneType)$result;
    $Cont C_cont = ($Cont)(((linesQ_L_24Cont)(L_self))->ref0);
    return linesQ_L_23C_8cont(C_cont, G_1);
}
$Cont linesQ_L_24ContD___deserialize__($Cont self, $Serial$state state) {
    return $cont_restore(&linesQ_L_24ContG_methods, self, state);
}
struct $ContClass linesQ_L_24ContG_methods;
#line 43 "test/src/lines.act"
$R linesQ_L_18C_6cont (B_Show W_Apa_741, linesQ_Apa a, linesQ_main self, B_Show W_Apa_416, B_Iterable W_Apa_816, B_Show W_Apa_855, B_Number W_Apa_893, $Cont C_cont, int64_t C_7res) {
    #line 43 "test/src/lines.act"
    int64_t r = C_7res;
    #line 44 "test/src/lines.act"
    ((B_NoneType (*) (B_Show, B_tuple, B_str, B_str, bool, bool))B_print)(W_Apa_741, $NEWTUPLE(2, ((B_str)&linesQ_str$2), toB_int(r)), (&ascii_char_strs[32]), (&ascii_char_strs[10]), false, false);
    #line 45 "test/src/lines.act"
    ((B_Msg (*) ($WORD, $action))((linesQ_Apa)(a))->$class->compute)(a, (($action)linesQ_L_20actionG_new(W_Apa_741, self)));
    #line 46 "test/src/lines.act"
    ((B_NoneType (*) (B_Show, B_tuple, B_str, B_str, bool, bool))B_print)(W_Apa_416, $NEWTUPLE(1, ((B_str)&linesQ_str$3)), (&ascii_char_strs[32]), (&ascii_char_strs[10]), false, false);
    #line 49 "test/src/lines.act"
    int64_t v = 0LL;
    #line 50 "test/src/lines.act"
    if (v == 0LL) {
        #line 51 "test/src/lines.act"
        ((B_NoneType (*) (B_Show, B_tuple, B_str, B_str, bool, bool))B_print)(W_Apa_416, $NEWTUPLE(1, ((B_str)&linesQ_str$4)), (&ascii_char_strs[32]), (&ascii_char_strs[10]), false, false);
        #line 52 "test/src/lines.act"
        if (v < 1LL) {
            #line 53 "test/src/lines.act"
            ((B_NoneType (*) (B_Show, B_tuple, B_str, B_str, bool, bool))B_print)(W_Apa_416, $NEWTUPLE(1, ((B_str)&linesQ_str$5)), (&ascii_char_strs[32]), (&ascii_char_strs[10]), false, false);
        }
        else if (v == -1LL) {
            #line 55 "test/src/lines.act"
            ((B_NoneType (*) (B_Show, B_tuple, B_str, B_str, bool, bool))B_print)(W_Apa_416, $NEWTUPLE(1, ((B_str)&linesQ_str$6)), (&ascii_char_strs[32]), (&ascii_char_strs[10]), false, false);
        }
        else {
            #line 57 "test/src/lines.act"
            ((B_NoneType (*) (B_Show, B_tuple, B_str, B_str, bool, bool))B_print)(W_Apa_416, $NEWTUPLE(1, ((B_str)&linesQ_str$7)), (&ascii_char_strs[32]), (&ascii_char_strs[10]), false, false);
        }
    }
    else if (v == 1LL) {
        #line 59 "test/src/lines.act"
        ((B_NoneType (*) (B_Show, B_tuple, B_str, B_str, bool, bool))B_print)(W_Apa_416, $NEWTUPLE(1, ((B_str)&linesQ_str$8)), (&ascii_char_strs[32]), (&ascii_char_strs[10]), false, false);
    }
    else {
        #line 61 "test/src/lines.act"
        ((B_NoneType (*) (B_Show, B_tuple, B_str, B_str, bool, bool))B_print)(W_Apa_416, $NEWTUPLE(1, ((B_str)&linesQ_str$9)), (&ascii_char_strs[32]), (&ascii_char_strs[10]), false, false);
    }
    #line 64 "test/src/lines.act"
    int64_t i = 0LL;
    #line 65 "test/src/lines.act"
    while (true) {
        if (i < 3LL) {
        }
        else {
            #line 75 "test/src/lines.act"
            ((B_NoneType (*) (B_Show, B_tuple, B_str, B_str, bool, bool))B_print)(W_Apa_416, $NEWTUPLE(1, ((B_str)&linesQ_str$10)), (&ascii_char_strs[32]), (&ascii_char_strs[10]), false, false);
            break;
        }
        #line 66 "test/src/lines.act"
        i = (((int64_t)(i + 1LL)));
        #line 67 "test/src/lines.act"
        if (i == 1LL) {
            #line 68 "test/src/lines.act"
            ((B_NoneType (*) (B_Show, B_tuple, B_str, B_str, bool, bool))B_print)(W_Apa_416, $NEWTUPLE(1, ((B_str)&linesQ_str$11)), (&ascii_char_strs[32]), (&ascii_char_strs[10]), false, false);
            #line 69 "test/src/lines.act"
            continue;
        }
        #line 70 "test/src/lines.act"
        if (i == 2LL) {
            #line 71 "test/src/lines.act"
            ((B_NoneType (*) (B_Show, B_tuple, B_str, B_str, bool, bool))B_print)(W_Apa_416, $NEWTUPLE(1, ((B_str)&linesQ_str$12)), (&ascii_char_strs[32]), (&ascii_char_strs[10]), false, false);
            #line 72 "test/src/lines.act"
            break;
        }
        #line 73 "test/src/lines.act"
        ((B_NoneType (*) (B_Show, B_tuple, B_str, B_str, bool, bool))B_print)(W_Apa_741, $NEWTUPLE(2, ((B_str)&linesQ_str$13), toB_int(i)), (&ascii_char_strs[32]), (&ascii_char_strs[10]), false, false);
    }
    #line 78 "test/src/lines.act"
    B_Iterator N_14iter = ((B_Iterator (*) ($WORD, B_list))((B_Iterable)(W_Apa_816))->$class->__iter__)(W_Apa_816, B_list_pack_int(B_mk_list(3, toB_int(1LL) , toB_int(2LL) , toB_int(3LL))));
    #line 78 "test/src/lines.act"
    while (true) {
        $MaybeWord N_15maybe;
        B_Iterator N_15maybeG_next_iter = N_14iter;
        N_15maybe.just = N_15maybeG_next_iter->$class->__next__(N_15maybeG_next_iter, &N_15maybe.val);
        int64_t j;
        if (N_15maybe.just) {
            j = ((B_int)N_15maybe.val)->val;
            #line 79 "test/src/lines.act"
            if (j == 2LL) {
                #line 80 "test/src/lines.act"
                continue;
            }
            #line 81 "test/src/lines.act"
            ((B_NoneType (*) (B_Show, B_tuple, B_str, B_str, bool, bool))B_print)(W_Apa_741, $NEWTUPLE(2, ((B_str)&linesQ_str$14), toB_int(j)), (&ascii_char_strs[32]), (&ascii_char_strs[10]), false, false);
        }
        else {
            break;
        }
    }
    #line 84 "test/src/lines.act"
    B_BaseException N_19xx;
    {
        struct JumpBuf $frame;
        if ($PUSHF(&$frame)) {
            {
                struct JumpBuf $frame;
                if ($PUSH(&$frame)) {
                    #line 85 "test/src/lines.act"
                    if (v == 0LL) {
                        #line 86 "test/src/lines.act"
                        $RAISE(((B_BaseException)$exceptionShow((B_Show)((B_Show)((B_Show)B_ShowD_ExceptionG_new())), (B_BaseException)B_ValueErrorG_new(((B_str)&linesQ_str$15)))));
                        __builtin_unreachable();
                    }
                    #line 87 "test/src/lines.act"
                    ((B_NoneType (*) (B_Show, B_tuple, B_str, B_str, bool, bool))B_print)(W_Apa_416, $NEWTUPLE(1, ((B_str)&linesQ_str$16)), (&ascii_char_strs[32]), (&ascii_char_strs[10]), false, false);
                    $DROP();
                }
                else {
                    B_BaseException N_18x = $POP();
                    B_ValueError e;
                    if ($ISINSTANCE0(N_18x, B_ValueError)) {
                        e = ((B_ValueError)N_18x);
                        #line 89 "test/src/lines.act"
                        ((B_NoneType (*) (B_Show, B_tuple, B_str, B_str, bool, bool))B_print)(W_Apa_855, $NEWTUPLE(2, ((B_str)&linesQ_str$17), ((B_str)&linesQ_str$18)), (&ascii_char_strs[32]), (&ascii_char_strs[10]), false, false);
                    }
                    else {
                        $RAISE(N_18x);
                        __builtin_unreachable();
                    }
                }
            }
            $RAISE(((B_BaseException)$SEQG_new()));
            __builtin_unreachable();
        }
        else {
            N_19xx = $POP();
            #line 91 "test/src/lines.act"
            ((B_NoneType (*) (B_Show, B_tuple, B_str, B_str, bool, bool))B_print)(W_Apa_416, $NEWTUPLE(1, ((B_str)&linesQ_str$19)), (&ascii_char_strs[32]), (&ascii_char_strs[10]), false, false);
            if ($ISINSTANCE0(N_19xx, $SEQ)) {
            }
            else {
                $RAISE(N_19xx);
                __builtin_unreachable();
            }
        }
    }
    #line 94 "test/src/lines.act"
    $AFTER(toB_float(1), (($Cont)((linesQ_L_21proc)$Proc0_R2_new(&linesQ_L_21procG_methods, W_Apa_741, self))));
    #line 100 "test/src/lines.act"
    return linesQ_L_22nop($SKIPRES((($Cont)((linesQ_L_24Cont)$Cont_R1_new(&linesQ_L_24ContG_methods, C_cont)))));
}
$R linesQ_L_25ContD___call__($Cont $closure, $WORD $result) {
    linesQ_L_25Cont L_self = (linesQ_L_25Cont)$closure;
    B_int G_1 = (B_int)$result;
    B_Show W_Apa_741 = (B_Show)(((linesQ_L_25Cont)(L_self))->ref0);
    linesQ_Apa a = (linesQ_Apa)(((linesQ_L_25Cont)(L_self))->ref1);
    linesQ_main self = (linesQ_main)(((linesQ_L_25Cont)(L_self))->ref2);
    B_Show W_Apa_416 = (B_Show)(((linesQ_L_25Cont)(L_self))->ref3);
    B_Iterable W_Apa_816 = (B_Iterable)(((linesQ_L_25Cont)(L_self))->ref4);
    B_Show W_Apa_855 = (B_Show)(((linesQ_L_25Cont)(L_self))->ref5);
    B_Number W_Apa_893 = (B_Number)(((linesQ_L_25Cont)(L_self))->ref6);
    $Cont C_cont = ($Cont)(((linesQ_L_25Cont)(L_self))->ref7);
    return linesQ_L_18C_6cont(W_Apa_741, a, self, W_Apa_416, W_Apa_816, W_Apa_855, W_Apa_893, C_cont, ((B_int)G_1)->val);
}
$Cont linesQ_L_25ContD___deserialize__($Cont self, $Serial$state state) {
    return $cont_restore(&linesQ_L_25ContG_methods, self, state);
}
struct $ContClass linesQ_L_25ContG_methods;
$R linesQ_L_26procD___call__($proc $closure, $Cont $continuation) {
    linesQ_L_26proc L_self = (linesQ_L_26proc)$closure;
    $Cont C_cont = ($Cont)$continuation;
    linesQ_main self = (linesQ_main)(((linesQ_L_26proc)(L_self))->ref0);
    return (($R (*) ($WORD, $Cont))((linesQ_main)(self))->$class->__startup__G_local)(self, C_cont);
}
$proc linesQ_L_26procD___deserialize__($proc self, $Serial$state state) {
    return $proc0_restore(&linesQ_L_26procG_methods, self, state);
}
struct $Proc0Class linesQ_L_26procG_methods;
#line 1 "test/src/lines.act"
B_NoneType linesQ_ApaD___init__ (linesQ_Apa self) {
    ((B_NoneType (*) (B_Actor))B_ActorG_methods.__init__)(acton_wbar_object(((B_Actor)self), sizeof(struct B_Actor)));
    ((B_Actor)self);
    #line 2 "test/src/lines.act"
    ((linesQ_Apa)(self))->apa = 2001LL;
    #line 6 "test/src/lines.act"
    ((linesQ_Apa)(self))->apb = 2002LL;
    #line 16 "test/src/lines.act"
    ((linesQ_Apa)(self))->y = 123LL;
    return B_None;
}
#line 3 "test/src/lines.act"
$R linesQ_ApaD_setupG_local (linesQ_Apa self, $Cont C_cont, $action cb) {
    B_Show W_Apa_59 = (B_Show)B_ShowD_strG_witness;
    B_Show W_Apa_17 = ((B_Show)linesQ_W_582module);
    #line 4 "test/src/lines.act"
    ((B_NoneType (*) (B_Show, B_tuple, B_str, B_str, bool, bool))B_print)(W_Apa_17, $NEWTUPLE(1, ((B_str)&linesQ_str$20)), (&ascii_char_strs[32]), (&ascii_char_strs[10]), false, false);
    #line 5 "test/src/lines.act"
    ((B_Msg (*) ($WORD, B_int))(($action)(cb))->$class->__asyn__)(cb, toB_int(0LL));
    return $R_CONT(C_cont, B_None);
}
#line 7 "test/src/lines.act"
$R linesQ_ApaD_computeG_local (linesQ_Apa self, $Cont C_cont, $action cb) {
    B_Show W_Apa_139 = (B_Show)B_ShowD_strG_witness;
    B_Show W_Apa_66 = ((B_Show)linesQ_W_582module);
    #line 8 "test/src/lines.act"
    ((B_NoneType (*) (B_Show, B_tuple, B_str, B_str, bool, bool))B_print)(W_Apa_66, $NEWTUPLE(1, ((B_str)&linesQ_str$21)), (&ascii_char_strs[32]), (&ascii_char_strs[10]), false, false);
    #line 9 "test/src/lines.act"
    $action N_function = cb;
    #line 9 "test/src/lines.act"
    return $AWAIT((($Cont)((linesQ_L_2Cont)$Cont_R2_new(&linesQ_L_2ContG_methods, cb, C_cont))), ((B_Msg)((B_Msg (*) ($WORD, B_int))(($action)(N_function))->$class->__asyn__)(N_function, toB_int(1LL))));
}
#line 12 "test/src/lines.act"
$R linesQ_ApaD_noticeG_local (linesQ_Apa self, $Cont C_cont, int64_t i) {
    B_Show W_Apa_175 = (B_Show)B_ShowD_strG_witness;
    B_Show W_Apa_142 = ((B_Show)linesQ_W_582module);
    #line 13 "test/src/lines.act"
    ((B_NoneType (*) (B_Show, B_tuple, B_str, B_str, bool, bool))B_print)(W_Apa_142, $NEWTUPLE(1, ((B_str)&linesQ_str$22)), (&ascii_char_strs[32]), (&ascii_char_strs[10]), false, false);
    #line 14 "test/src/lines.act"
    int64_t N_2tmp = (((int64_t)(i + 1LL)));
    #line 14 "test/src/lines.act"
    return $R_CONT(C_cont, toB_int(N_2tmp));
}
#line 18 "test/src/lines.act"
$R linesQ_ApaD___startup__G_local (linesQ_Apa self, $Cont C_cont) {
    B_Show W_Apa_242 = (B_Show)B_ShowD_strG_witness;
    B_Show W_Apa_210 = ((B_Show)linesQ_W_582module);
    #line 19 "test/src/lines.act"
    return (($R (*) ($WORD, $Cont, $action))((linesQ_Apa)(self))->$class->setupG_local)(self, $SKIPRES((($Cont)((linesQ_L_4Cont)$Cont_R2_new(&linesQ_L_4ContG_methods, W_Apa_210, C_cont)))), (($action)((linesQ_L_6action)$Action_R1_new(&linesQ_L_6actionG_methods, self))));
}
#line 3 "test/src/lines.act"
B_Msg linesQ_ApaD_setup (linesQ_Apa self, $action cb) {
    return $ASYNC(((B_Actor)self), (($Cont)((linesQ_L_7proc)$Proc0_R2_new(&linesQ_L_7procG_methods, self, cb))));
}
#line 7 "test/src/lines.act"
B_Msg linesQ_ApaD_compute (linesQ_Apa self, $action cb) {
    return ((B_Msg)$ASYNC(((B_Actor)self), (($Cont)((linesQ_L_8proc)$Proc0_R2_new(&linesQ_L_8procG_methods, self, cb)))));
}
#line 12 "test/src/lines.act"
B_Msg linesQ_ApaD_notice (linesQ_Apa self, int64_t i) {
    return ((B_Msg)$ASYNC(((B_Actor)self), (($Cont)linesQ_L_9procG_new(self, i))));
}
#line 18 "test/src/lines.act"
B_Msg linesQ_ApaD___startup__ (linesQ_Apa self) {
    return $ASYNC(((B_Actor)self), (($Cont)((linesQ_L_10proc)$Proc0_R1_new(&linesQ_L_10procG_methods, self))));
}
void linesQ_ApaD___serialize__ (linesQ_Apa self, $Serial$state state) {
    B_ActorG_methods.__serialize__((B_Actor)self, state);
    $val_serialize(I64_ID, &self->apa, state);
    $val_serialize(I64_ID, &self->apb, state);
    $val_serialize(I64_ID, &self->y, state);
}
linesQ_Apa linesQ_ApaD___deserialize__ (linesQ_Apa self, $Serial$state state) {
    $WORD $tmp;
    if (!self) {
        self = acton_new(sizeof(struct linesQ_Apa), &linesQ_ApaG_methods, linesQ_ApaG_GCKIND);
        if (!state) {
            return self;
        }
        $DREGISTER(self, state);
    }
    B_ActorG_methods.__deserialize__((B_Actor)self, state);
    $tmp = $val_deserialize(state);
    memcpy(&self->apa, &$tmp, sizeof(self->apa));
    $tmp = $val_deserialize(state);
    memcpy(&self->apb, &$tmp, sizeof(self->apb));
    $tmp = $val_deserialize(state);
    memcpy(&self->y, &$tmp, sizeof(self->y));
    return self;
}
void linesQ_ApaD_GCfinalizer (void *obj, void *cdata) {
    linesQ_Apa self = (linesQ_Apa)obj;
    self->$class->__cleanup__(self);
}
linesQ_Apa linesQ_ApaG_new() {
    linesQ_Apa $tmp = acton_new(sizeof(struct linesQ_Apa), &linesQ_ApaG_methods, linesQ_ApaG_GCKIND);
    linesQ_ApaG_methods.__init__($tmp);
    return $tmp;
}
struct linesQ_ApaG_class linesQ_ApaG_methods;
#line 23 "test/src/lines.act"
B_NoneType linesQ_BepaD___init__ (linesQ_Bepa self) {
    ((B_NoneType (*) (B_Actor))B_ActorG_methods.__init__)(acton_wbar_object(((B_Actor)self), sizeof(struct B_Actor)));
    ((B_Actor)self);
    return B_None;
}
#line 24 "test/src/lines.act"
$R linesQ_BepaD_callbackG_local (linesQ_Bepa self, $Cont C_cont, int64_t i) {
    B_Show W_Apa_293 = (B_Show)B_ShowD_strG_witness;
    B_Show W_Apa_258 = ((B_Show)linesQ_W_678module);
    #line 25 "test/src/lines.act"
    ((B_NoneType (*) (B_Show, B_tuple, B_str, B_str, bool, bool))B_print)(W_Apa_258, $NEWTUPLE(2, ((B_str)&linesQ_str$23), toB_int(i)), (&ascii_char_strs[32]), (&ascii_char_strs[10]), false, false);
    #line 26 "test/src/lines.act"
    int64_t N_5tmp = (((int64_t)(i + 1LL)));
    #line 26 "test/src/lines.act"
    return $R_CONT(C_cont, toB_int(N_5tmp));
}
#line 28 "test/src/lines.act"
$R linesQ_BepaD___startup__G_local (linesQ_Bepa self, $Cont C_cont) {
    B_Show W_Apa_323 = (B_Show)B_ShowD_strG_witness;
    B_Show W_Apa_297 = ((B_Show)linesQ_W_582module);
    #line 29 "test/src/lines.act"
    ((B_NoneType (*) (B_Show, B_tuple, B_str, B_str, bool, bool))B_print)(W_Apa_297, $NEWTUPLE(1, ((B_str)&linesQ_str$24)), (&ascii_char_strs[32]), (&ascii_char_strs[10]), false, false);
    return $R_CONT(C_cont, B_None);
}
#line 24 "test/src/lines.act"
B_Msg linesQ_BepaD_callback (linesQ_Bepa self, int64_t i) {
    return ((B_Msg)$ASYNC(((B_Actor)self), (($Cont)linesQ_L_11procG_new(self, i))));
}
#line 28 "test/src/lines.act"
B_Msg linesQ_BepaD___startup__ (linesQ_Bepa self) {
    return $ASYNC(((B_Actor)self), (($Cont)((linesQ_L_12proc)$Proc0_R1_new(&linesQ_L_12procG_methods, self))));
}
void linesQ_BepaD___serialize__ (linesQ_Bepa self, $Serial$state state) {
    B_ActorG_methods.__serialize__((B_Actor)self, state);
}
linesQ_Bepa linesQ_BepaD___deserialize__ (linesQ_Bepa self, $Serial$state state) {
    $WORD $tmp;
    if (!self) {
        self = acton_new(sizeof(struct linesQ_Bepa), &linesQ_BepaG_methods, linesQ_BepaG_GCKIND);
        if (!state) {
            return self;
        }
        $DREGISTER(self, state);
    }
    B_ActorG_methods.__deserialize__((B_Actor)self, state);
    return self;
}
void linesQ_BepaD_GCfinalizer (void *obj, void *cdata) {
    linesQ_Bepa self = (linesQ_Bepa)obj;
    self->$class->__cleanup__(self);
}
linesQ_Bepa linesQ_BepaG_new() {
    linesQ_Bepa $tmp = acton_new(sizeof(struct linesQ_Bepa), &linesQ_BepaG_methods, linesQ_BepaG_GCKIND);
    linesQ_BepaG_methods.__init__($tmp);
    return $tmp;
}
struct linesQ_BepaG_class linesQ_BepaG_methods;
#line 31 "test/src/lines.act"
B_NoneType linesQ_mainD___init__ (linesQ_main self, B_Env env) {
    ACTON_STORE_ATTR(((linesQ_main)(self)), mainD_linesD_envG_capture, env);
    ((B_NoneType (*) (B_Actor))B_ActorG_methods.__init__)(acton_wbar_object(((B_Actor)self), sizeof(struct B_Actor)));
    ((B_Actor)self);
    return B_None;
}
#line 32 "test/src/lines.act"
$R linesQ_mainD___startup__G_local (linesQ_main self, $Cont C_cont) {
    B_Show W_Apa_942 = (B_Show)B_ShowD_strG_witness;
    B_Show W_Apa_416 = ((B_Show)linesQ_W_582module);
    B_Show W_Apa_741 = ((B_Show)linesQ_W_678module);
    B_Iterable W_Apa_816 = (B_Iterable)B_SequenceD_listG_witness->W_Collection;
    B_Show W_Apa_855 = ((B_Show)linesQ_W_731module);
    B_Number W_Apa_893 = (B_Number)B_RealFloatD_floatG_witness;
    #line 38 "test/src/lines.act"
    linesQ_Apa a = linesQ_ApaG_newact();
    #line 39 "test/src/lines.act"
    linesQ_Bepa b = linesQ_BepaG_newact();
    #line 40 "test/src/lines.act"
    ((B_NoneType (*) (B_Show, B_tuple, B_str, B_str, bool, bool))B_print)(W_Apa_416, $NEWTUPLE(1, ((B_str)&linesQ_str$25)), (&ascii_char_strs[32]), (&ascii_char_strs[10]), false, false);
    #line 41 "test/src/lines.act"
    ((B_Msg (*) ($WORD, $action))((linesQ_Apa)(a))->$class->setup)(a, (($action)((linesQ_L_15action)$Action_R1_new(&linesQ_L_15actionG_methods, a))));
    #line 42 "test/src/lines.act"
    B_Msg x = ((B_Msg (*) ($WORD, $action))((linesQ_Apa)(a))->$class->compute)(a, (($action)((linesQ_L_17action)$Action_R1_new(&linesQ_L_17actionG_methods, b))));
    #line 43 "test/src/lines.act"
    return $AWAIT((($Cont)((linesQ_L_25Cont)$Cont_R8_new(&linesQ_L_25ContG_methods, W_Apa_741, a, self, W_Apa_416, W_Apa_816, W_Apa_855, W_Apa_893, C_cont))), x);
}
#line 32 "test/src/lines.act"
B_Msg linesQ_mainD___startup__ (linesQ_main self) {
    return $ASYNC(((B_Actor)self), (($Cont)((linesQ_L_26proc)$Proc0_R1_new(&linesQ_L_26procG_methods, self))));
}
void linesQ_mainD___serialize__ (linesQ_main self, $Serial$state state) {
    B_ActorG_methods.__serialize__((B_Actor)self, state);
    $step_serialize(self->mainD_linesD_envG_capture, state);
}
linesQ_main linesQ_mainD___deserialize__ (linesQ_main self, $Serial$state state) {
    $WORD $tmp;
    if (!self) {
        self = acton_new(sizeof(struct linesQ_main), &linesQ_mainG_methods, linesQ_mainG_GCKIND);
        if (!state) {
            return self;
        }
        $DREGISTER(self, state);
    }
    B_ActorG_methods.__deserialize__((B_Actor)self, state);
    ACTON_STORE_ATTR(self, mainD_linesD_envG_capture, $step_deserialize(state));
    return self;
}
void linesQ_mainD_GCfinalizer (void *obj, void *cdata) {
    linesQ_main self = (linesQ_main)obj;
    self->$class->__cleanup__(self);
}
linesQ_main linesQ_mainG_new(B_Env G_1) {
    linesQ_main $tmp = acton_new(sizeof(struct linesQ_main), &linesQ_mainG_methods, linesQ_mainG_GCKIND);
    linesQ_mainG_methods.__init__($tmp, G_1);
    return $tmp;
}
struct linesQ_mainG_class linesQ_mainG_methods;
#line 1 "test/src/lines.act"
linesQ_Apa linesQ_ApaG_newact () {
    B_Actor N_construction_parent = $ConstructionBegin();
    linesQ_Apa G_act;
    {
        struct JumpBuf $frame;
        if ($PUSH(&$frame)) {
            G_act = $NEWACTOR(linesQ_Apa);
            $ConstructionEnter(((B_Actor)G_act));
            if ((void*)G_act->$class->__cleanup__ != (void*)B_ActorD___cleanup__) $InstallFinalizer(G_act, linesQ_ApaD_GCfinalizer);
            ((B_NoneType (*) ($WORD))((linesQ_Apa)(G_act))->$class->__init__)(G_act);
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
#line 23 "test/src/lines.act"
linesQ_Bepa linesQ_BepaG_newact () {
    B_Actor N_construction_parent = $ConstructionBegin();
    linesQ_Bepa G_act;
    {
        struct JumpBuf $frame;
        if ($PUSH(&$frame)) {
            G_act = $NEWACTOR(linesQ_Bepa);
            $ConstructionEnter(((B_Actor)G_act));
            if ((void*)G_act->$class->__cleanup__ != (void*)B_ActorD___cleanup__) $InstallFinalizer(G_act, linesQ_BepaD_GCfinalizer);
            ((B_NoneType (*) ($WORD))((linesQ_Bepa)(G_act))->$class->__init__)(G_act);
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
#line 31 "test/src/lines.act"
linesQ_main linesQ_mainG_newact (B_Env env) {
    B_Actor N_construction_parent = $ConstructionBegin();
    linesQ_main G_act;
    {
        struct JumpBuf $frame;
        if ($PUSH(&$frame)) {
            G_act = $NEWACTOR(linesQ_main);
            $ConstructionEnter(((B_Actor)G_act));
            if ((void*)G_act->$class->__cleanup__ != (void*)B_ActorD___cleanup__) $InstallFinalizer(G_act, linesQ_mainD_GCfinalizer);
            ((B_NoneType (*) ($WORD, B_Env))((linesQ_main)(G_act))->$class->__init__)(G_act, env);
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
static void linesQ___init__$g0 () {
    linesQ_W_581module = (B_ShowD_str)B_ShowD_strG_witness;
    linesQ_W_582module = $ShowTupleG_new(((B_tuple)((B_tuple)$NEWTUPLE(1, linesQ_W_581module))));
    linesQ_W_731module = $ShowTupleG_new(((B_tuple)((B_tuple)$NEWTUPLE(2, linesQ_W_581module, linesQ_W_581module))));
    linesQ_W_1module = (B_ShowD_int)B_ShowD_intG_witness;
    linesQ_W_Apa_1133 = ((B_Show)linesQ_W_1module);
    linesQ_W_678module = $ShowTupleG_new(((B_tuple)((B_tuple)$NEWTUPLE(2, linesQ_W_581module, linesQ_W_1module))));
}
int linesQ_done$ = 0;
void linesQ___init__ () {
    if (linesQ_done$) return;
    linesQ_done$ = 1;
    $cont_class_init(&linesQ_L_2ContG_methods, "linesQ_L_2Cont", &$Cont_R2_shape, linesQ_L_2ContD___call__, linesQ_L_2ContD___deserialize__);
    ACTON_GC_DESCRIBE(&linesQ_L_2ContG_methods.methods, struct $Cont_R2, $Cont_R2G_GCFIELDS);
    $cont_class_init(&linesQ_L_4ContG_methods, "linesQ_L_4Cont", &$Cont_R2_shape, linesQ_L_4ContD___call__, linesQ_L_4ContD___deserialize__);
    ACTON_GC_DESCRIBE(&linesQ_L_4ContG_methods.methods, struct $Cont_R2, $Cont_R2G_GCFIELDS);
    $action1_class_init(&linesQ_L_6actionG_methods, "linesQ_L_6action", linesQ_L_6actionD___asyn__, linesQ_L_6actionD___deserialize__);
    ACTON_GC_DESCRIBE(&linesQ_L_6actionG_methods, struct $Action_R1, $Action_R1G_GCFIELDS);
    $proc0_class_init(&linesQ_L_7procG_methods, "linesQ_L_7proc", &$Proc0_R2_shape, linesQ_L_7procD___call__, linesQ_L_7procD___deserialize__);
    ACTON_GC_DESCRIBE(&linesQ_L_7procG_methods.methods, struct $Proc0_R2, $Proc0_R2G_GCFIELDS);
    $proc0_class_init(&linesQ_L_8procG_methods, "linesQ_L_8proc", &$Proc0_R2_shape, linesQ_L_8procD___call__, linesQ_L_8procD___deserialize__);
    ACTON_GC_DESCRIBE(&linesQ_L_8procG_methods.methods, struct $Proc0_R2, $Proc0_R2G_GCFIELDS);
    {
        linesQ_L_9procG_methods.$name = "linesQ_L_9proc";
        ACTON_GC_DESCRIBE(&linesQ_L_9procG_methods, struct linesQ_L_9proc, linesQ_L_9procG_GCFIELDS);
        linesQ_L_9procG_methods.$superclass = ($SuperG_class)&$procG_methods;
        linesQ_L_9procG_methods.__init__ = NULL;
        linesQ_L_9procG_methods.__call__ = ($R (*) (linesQ_L_9proc, $Cont))linesQ_L_9procD___call__;
        linesQ_L_9procG_methods.__serialize__ = linesQ_L_9procD___serialize__;
        linesQ_L_9procG_methods.__deserialize__ = linesQ_L_9procD___deserialize__;
        $register(&linesQ_L_9procG_methods);
    }
    $proc0_class_init(&linesQ_L_10procG_methods, "linesQ_L_10proc", &$Proc0_R1_shape, linesQ_L_10procD___call__, linesQ_L_10procD___deserialize__);
    ACTON_GC_DESCRIBE(&linesQ_L_10procG_methods.methods, struct $Proc0_R1, $Proc0_R1G_GCFIELDS);
    {
        linesQ_L_11procG_methods.$name = "linesQ_L_11proc";
        ACTON_GC_DESCRIBE(&linesQ_L_11procG_methods, struct linesQ_L_11proc, linesQ_L_11procG_GCFIELDS);
        linesQ_L_11procG_methods.$superclass = ($SuperG_class)&$procG_methods;
        linesQ_L_11procG_methods.__init__ = NULL;
        linesQ_L_11procG_methods.__call__ = ($R (*) (linesQ_L_11proc, $Cont))linesQ_L_11procD___call__;
        linesQ_L_11procG_methods.__serialize__ = linesQ_L_11procD___serialize__;
        linesQ_L_11procG_methods.__deserialize__ = linesQ_L_11procD___deserialize__;
        $register(&linesQ_L_11procG_methods);
    }
    $proc0_class_init(&linesQ_L_12procG_methods, "linesQ_L_12proc", &$Proc0_R1_shape, linesQ_L_12procD___call__, linesQ_L_12procD___deserialize__);
    ACTON_GC_DESCRIBE(&linesQ_L_12procG_methods.methods, struct $Proc0_R1, $Proc0_R1G_GCFIELDS);
    $action1_class_init(&linesQ_L_15actionG_methods, "linesQ_L_15action", linesQ_L_15actionD___asyn__, linesQ_L_15actionD___deserialize__);
    ACTON_GC_DESCRIBE(&linesQ_L_15actionG_methods, struct $Action_R1, $Action_R1G_GCFIELDS);
    $action1_class_init(&linesQ_L_17actionG_methods, "linesQ_L_17action", linesQ_L_17actionD___asyn__, linesQ_L_17actionD___deserialize__);
    ACTON_GC_DESCRIBE(&linesQ_L_17actionG_methods, struct $Action_R1, $Action_R1G_GCFIELDS);
    {
        linesQ_L_19procG_methods.$name = "linesQ_L_19proc";
        ACTON_GC_DESCRIBE(&linesQ_L_19procG_methods, struct linesQ_L_19proc, linesQ_L_19procG_GCFIELDS);
        linesQ_L_19procG_methods.$superclass = ($SuperG_class)&$procG_methods;
        linesQ_L_19procG_methods.__init__ = NULL;
        linesQ_L_19procG_methods.__call__ = ($R (*) (linesQ_L_19proc, $Cont))linesQ_L_19procD___call__;
        linesQ_L_19procG_methods.__serialize__ = linesQ_L_19procD___serialize__;
        linesQ_L_19procG_methods.__deserialize__ = linesQ_L_19procD___deserialize__;
        $register(&linesQ_L_19procG_methods);
    }
    {
        linesQ_L_20actionG_methods.$name = "linesQ_L_20action";
        ACTON_GC_DESCRIBE(&linesQ_L_20actionG_methods, struct linesQ_L_20action, linesQ_L_20actionG_GCFIELDS);
        linesQ_L_20actionG_methods.$superclass = ($SuperG_class)&$actionG_methods;
        linesQ_L_20actionG_methods.__init__ = NULL;
        linesQ_L_20actionG_methods.__asyn__ = (B_Msg (*) (linesQ_L_20action, B_int))linesQ_L_20actionD___asyn__;
        linesQ_L_20actionG_methods.__serialize__ = linesQ_L_20actionD___serialize__;
        linesQ_L_20actionG_methods.__deserialize__ = linesQ_L_20actionD___deserialize__;
        $register(&linesQ_L_20actionG_methods);
    }
    $proc0_class_init(&linesQ_L_21procG_methods, "linesQ_L_21proc", &$Proc0_R2_shape, linesQ_L_21procD___call__, linesQ_L_21procD___deserialize__);
    ACTON_GC_DESCRIBE(&linesQ_L_21procG_methods.methods, struct $Proc0_R2, $Proc0_R2G_GCFIELDS);
    $cont_class_init(&linesQ_L_24ContG_methods, "linesQ_L_24Cont", &$Cont_R1_shape, linesQ_L_24ContD___call__, linesQ_L_24ContD___deserialize__);
    ACTON_GC_DESCRIBE(&linesQ_L_24ContG_methods.methods, struct $Cont_R1, $Cont_R1G_GCFIELDS);
    $cont_class_init(&linesQ_L_25ContG_methods, "linesQ_L_25Cont", &$Cont_R8_shape, linesQ_L_25ContD___call__, linesQ_L_25ContD___deserialize__);
    ACTON_GC_DESCRIBE(&linesQ_L_25ContG_methods.methods, struct $Cont_R8, $Cont_R8G_GCFIELDS);
    $proc0_class_init(&linesQ_L_26procG_methods, "linesQ_L_26proc", &$Proc0_R1_shape, linesQ_L_26procD___call__, linesQ_L_26procD___deserialize__);
    ACTON_GC_DESCRIBE(&linesQ_L_26procG_methods.methods, struct $Proc0_R1, $Proc0_R1G_GCFIELDS);
    {
        linesQ_ApaG_methods.$name = "linesQ_Apa";
        ACTON_GC_DESCRIBE(&linesQ_ApaG_methods, struct linesQ_Apa, linesQ_ApaG_GCFIELDS);
        linesQ_ApaG_methods.$superclass = ($SuperG_class)&B_ActorG_methods;
        linesQ_ApaG_methods.__resume__ = (B_NoneType (*) (linesQ_Apa))B_ActorG_methods.__resume__;
        linesQ_ApaG_methods.__cleanup__ = (B_NoneType (*) (linesQ_Apa))B_ActorG_methods.__cleanup__;
        linesQ_ApaG_methods.__init__ = (B_NoneType (*) (linesQ_Apa))linesQ_ApaD___init__;
        linesQ_ApaG_methods.setupG_local = ($R (*) (linesQ_Apa, $Cont, $action))linesQ_ApaD_setupG_local;
        linesQ_ApaG_methods.computeG_local = ($R (*) (linesQ_Apa, $Cont, $action))linesQ_ApaD_computeG_local;
        linesQ_ApaG_methods.noticeG_local = ($R (*) (linesQ_Apa, $Cont, int64_t))linesQ_ApaD_noticeG_local;
        linesQ_ApaG_methods.__startup__G_local = ($R (*) (linesQ_Apa, $Cont))linesQ_ApaD___startup__G_local;
        linesQ_ApaG_methods.setup = (B_Msg (*) (linesQ_Apa, $action))linesQ_ApaD_setup;
        linesQ_ApaG_methods.compute = (B_Msg (*) (linesQ_Apa, $action))linesQ_ApaD_compute;
        linesQ_ApaG_methods.notice = (B_Msg (*) (linesQ_Apa, int64_t))linesQ_ApaD_notice;
        linesQ_ApaG_methods.__startup__ = (B_Msg (*) (linesQ_Apa))linesQ_ApaD___startup__;
        linesQ_ApaG_methods.__serialize__ = linesQ_ApaD___serialize__;
        linesQ_ApaG_methods.__deserialize__ = linesQ_ApaD___deserialize__;
        $register(&linesQ_ApaG_methods);
    }
    {
        linesQ_BepaG_methods.$name = "linesQ_Bepa";
        ACTON_GC_DESCRIBE(&linesQ_BepaG_methods, struct linesQ_Bepa, linesQ_BepaG_GCFIELDS);
        linesQ_BepaG_methods.$superclass = ($SuperG_class)&B_ActorG_methods;
        linesQ_BepaG_methods.__resume__ = (B_NoneType (*) (linesQ_Bepa))B_ActorG_methods.__resume__;
        linesQ_BepaG_methods.__cleanup__ = (B_NoneType (*) (linesQ_Bepa))B_ActorG_methods.__cleanup__;
        linesQ_BepaG_methods.__init__ = (B_NoneType (*) (linesQ_Bepa))linesQ_BepaD___init__;
        linesQ_BepaG_methods.callbackG_local = ($R (*) (linesQ_Bepa, $Cont, int64_t))linesQ_BepaD_callbackG_local;
        linesQ_BepaG_methods.__startup__G_local = ($R (*) (linesQ_Bepa, $Cont))linesQ_BepaD___startup__G_local;
        linesQ_BepaG_methods.callback = (B_Msg (*) (linesQ_Bepa, int64_t))linesQ_BepaD_callback;
        linesQ_BepaG_methods.__startup__ = (B_Msg (*) (linesQ_Bepa))linesQ_BepaD___startup__;
        linesQ_BepaG_methods.__serialize__ = linesQ_BepaD___serialize__;
        linesQ_BepaG_methods.__deserialize__ = linesQ_BepaD___deserialize__;
        $register(&linesQ_BepaG_methods);
    }
    {
        linesQ_mainG_methods.$name = "linesQ_main";
        ACTON_GC_DESCRIBE(&linesQ_mainG_methods, struct linesQ_main, linesQ_mainG_GCFIELDS);
        linesQ_mainG_methods.$superclass = ($SuperG_class)&B_ActorG_methods;
        linesQ_mainG_methods.__resume__ = (B_NoneType (*) (linesQ_main))B_ActorG_methods.__resume__;
        linesQ_mainG_methods.__cleanup__ = (B_NoneType (*) (linesQ_main))B_ActorG_methods.__cleanup__;
        linesQ_mainG_methods.__init__ = (B_NoneType (*) (linesQ_main, B_Env))linesQ_mainD___init__;
        linesQ_mainG_methods.__startup__G_local = ($R (*) (linesQ_main, $Cont))linesQ_mainD___startup__G_local;
        linesQ_mainG_methods.__startup__ = (B_Msg (*) (linesQ_main))linesQ_mainD___startup__;
        linesQ_mainG_methods.__serialize__ = linesQ_mainD___serialize__;
        linesQ_mainG_methods.__deserialize__ = linesQ_mainD___deserialize__;
        $register(&linesQ_mainG_methods);
    }
    linesQ___init__$g0();
}