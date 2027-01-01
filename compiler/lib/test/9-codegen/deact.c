/* Acton impl hash: test-hash */
#include "rts/common.h"
#include "out/types/deact.h"
static const struct B_str deactQ_str$0 = {&B_strG_methods, 3, 3, (unsigned char *)"Apa"};
static const struct B_str deactQ_str$1 = {&B_strG_methods, 6, 6, (unsigned char *)"myproc"};
static const struct B_str deactQ_str$2 = {&B_strG_methods, 3, 3, (unsigned char *)"r ="};
static const struct B_str deactQ_str$3 = {&B_strG_methods, 4, 4, (unsigned char *)"main"};
static const struct B_str deactQ_str$4 = {&B_strG_methods, 5, 5, (unsigned char *)"setup"};
static const struct B_str deactQ_str$5 = {&B_strG_methods, 7, 7, (unsigned char *)"compute"};
static const struct B_str deactQ_str$6 = {&B_strG_methods, 6, 6, (unsigned char *)"notice"};
static const struct B_str deactQ_str$7 = {&B_strG_methods, 8, 8, (unsigned char *)"callback"};
static const struct B_str deactQ_str$8 = {&B_strG_methods, 4, 4, (unsigned char *)"Bepa"};
static const struct B_str deactQ_str$9 = {&B_strG_methods, 5, 5, (unsigned char *)"-----"};
struct deactQ_L_9proc;
struct deactQ_L_11proc;
struct deactQ_L_19proc;
struct deactQ_L_20action;
typedef struct $Cont_R2 *deactQ_L_2Cont;
typedef struct $Cont_R2 *deactQ_L_4Cont;
typedef struct $Action_R1 *deactQ_L_6action;
typedef struct $Proc0_R2 *deactQ_L_7proc;
typedef struct $Proc0_R2 *deactQ_L_8proc;
typedef struct deactQ_L_9proc *deactQ_L_9proc;
typedef struct $Proc0_R1 *deactQ_L_10proc;
typedef struct deactQ_L_11proc *deactQ_L_11proc;
typedef struct $Proc0_R1 *deactQ_L_12proc;
typedef struct $Action_R1 *deactQ_L_15action;
typedef struct $Action_R1 *deactQ_L_17action;
typedef struct deactQ_L_19proc *deactQ_L_19proc;
typedef struct deactQ_L_20action *deactQ_L_20action;
typedef struct $Cont_R5 *deactQ_L_21Cont;
typedef struct $Proc0_R1 *deactQ_L_22proc;
$R deactQ_L_1C_2cont ($action, $Cont, int64_t);
$R deactQ_L_3C_4cont (B_Show, $Cont, B_NoneType);
struct deactQ_L_9procG_class {
    char *$name;
    GC_word $GCdescr;
    int $class_id;
    $SuperG_class $superclass;
    B_NoneType (*__init__) (deactQ_L_9proc, deactQ_Apa, int64_t);
    void (*__serialize__) (deactQ_L_9proc, $Serial$state);
    deactQ_L_9proc (*__deserialize__) (deactQ_L_9proc, $Serial$state);
    $R (*__call__) (deactQ_L_9proc, $Cont);
};
struct deactQ_L_9proc {
    struct deactQ_L_9procG_class *$class;
    deactQ_Apa self;
    int64_t i;
};
#define deactQ_L_9procG_GCFIELDS($F, $X) \
    $F(struct deactQ_L_9proc, self, $X) \
    $F(struct deactQ_L_9proc, i, $X)
#define deactQ_L_9procG_GCKIND ACTON_GC_KIND(struct deactQ_L_9proc, deactQ_L_9procG_GCFIELDS)
struct deactQ_L_11procG_class {
    char *$name;
    GC_word $GCdescr;
    int $class_id;
    $SuperG_class $superclass;
    B_NoneType (*__init__) (deactQ_L_11proc, deactQ_Bepa, int64_t);
    void (*__serialize__) (deactQ_L_11proc, $Serial$state);
    deactQ_L_11proc (*__deserialize__) (deactQ_L_11proc, $Serial$state);
    $R (*__call__) (deactQ_L_11proc, $Cont);
};
struct deactQ_L_11proc {
    struct deactQ_L_11procG_class *$class;
    deactQ_Bepa self;
    int64_t i;
};
#define deactQ_L_11procG_GCFIELDS($F, $X) \
    $F(struct deactQ_L_11proc, self, $X) \
    $F(struct deactQ_L_11proc, i, $X)
#define deactQ_L_11procG_GCKIND ACTON_GC_KIND(struct deactQ_L_11proc, deactQ_L_11procG_GCFIELDS)
$R deactQ_L_13myproc (B_Show, deactQ_main, $Cont, int64_t);
struct deactQ_L_19procG_class {
    char *$name;
    GC_word $GCdescr;
    int $class_id;
    $SuperG_class $superclass;
    B_NoneType (*__init__) (deactQ_L_19proc, int64_t, B_Show, deactQ_main);
    void (*__serialize__) (deactQ_L_19proc, $Serial$state);
    deactQ_L_19proc (*__deserialize__) (deactQ_L_19proc, $Serial$state);
    $R (*__call__) (deactQ_L_19proc, $Cont);
};
struct deactQ_L_19proc {
    struct deactQ_L_19procG_class *$class;
    B_Show W_Apa_455;
    deactQ_main self;
    int64_t G_1;
};
#define deactQ_L_19procG_GCFIELDS($F, $X) \
    $F(struct deactQ_L_19proc, W_Apa_455, $X) \
    $F(struct deactQ_L_19proc, self, $X) \
    $F(struct deactQ_L_19proc, G_1, $X)
#define deactQ_L_19procG_GCKIND ACTON_GC_KIND(struct deactQ_L_19proc, deactQ_L_19procG_GCFIELDS)
struct deactQ_L_20actionG_class {
    char *$name;
    GC_word $GCdescr;
    int $class_id;
    $SuperG_class $superclass;
    B_NoneType (*__init__) (deactQ_L_20action, B_Show, deactQ_main);
    void (*__serialize__) (deactQ_L_20action, $Serial$state);
    deactQ_L_20action (*__deserialize__) (deactQ_L_20action, $Serial$state);
    B_Msg (*__asyn__) (deactQ_L_20action, B_int);
};
struct deactQ_L_20action {
    struct deactQ_L_20actionG_class *$class;
    B_Show W_Apa_455;
    deactQ_main self;
};
#define deactQ_L_20actionG_GCFIELDS($F, $X) \
    $F(struct deactQ_L_20action, W_Apa_455, $X) \
    $F(struct deactQ_L_20action, self, $X)
#define deactQ_L_20actionG_GCKIND ACTON_GC_KIND(struct deactQ_L_20action, deactQ_L_20actionG_GCFIELDS)
$R deactQ_L_18C_6cont (B_Show, deactQ_Apa, deactQ_main, B_Show, $Cont, int64_t);
extern struct $ContClass deactQ_L_2ContG_methods;
$R deactQ_L_2ContD___call__($Cont $closure, $WORD $result);
$Cont deactQ_L_2ContD___deserialize__($Cont self, $Serial$state state);
extern struct $ContClass deactQ_L_4ContG_methods;
$R deactQ_L_4ContD___call__($Cont $closure, $WORD $result);
$Cont deactQ_L_4ContD___deserialize__($Cont self, $Serial$state state);
extern struct $Action1G_class deactQ_L_6actionG_methods;
B_Msg deactQ_L_6actionD___asyn__($action $closure, $WORD $arg1);
$action deactQ_L_6actionD___deserialize__($action self, $Serial$state state);
extern struct $Proc0Class deactQ_L_7procG_methods;
$R deactQ_L_7procD___call__($proc $closure, $Cont $continuation);
$proc deactQ_L_7procD___deserialize__($proc self, $Serial$state state);
extern struct $Proc0Class deactQ_L_8procG_methods;
$R deactQ_L_8procD___call__($proc $closure, $Cont $continuation);
$proc deactQ_L_8procD___deserialize__($proc self, $Serial$state state);
extern struct deactQ_L_9procG_class deactQ_L_9procG_methods;
deactQ_L_9proc deactQ_L_9procG_new(deactQ_Apa, int64_t);
$R deactQ_L_9procD___call__(deactQ_L_9proc L_self, $Cont C_cont);
extern struct $Proc0Class deactQ_L_10procG_methods;
$R deactQ_L_10procD___call__($proc $closure, $Cont $continuation);
$proc deactQ_L_10procD___deserialize__($proc self, $Serial$state state);
extern struct deactQ_L_11procG_class deactQ_L_11procG_methods;
deactQ_L_11proc deactQ_L_11procG_new(deactQ_Bepa, int64_t);
$R deactQ_L_11procD___call__(deactQ_L_11proc L_self, $Cont C_cont);
extern struct $Proc0Class deactQ_L_12procG_methods;
$R deactQ_L_12procD___call__($proc $closure, $Cont $continuation);
$proc deactQ_L_12procD___deserialize__($proc self, $Serial$state state);
extern struct $Action1G_class deactQ_L_15actionG_methods;
B_Msg deactQ_L_15actionD___asyn__($action $closure, $WORD $arg1);
$action deactQ_L_15actionD___deserialize__($action self, $Serial$state state);
extern struct $Action1G_class deactQ_L_17actionG_methods;
B_Msg deactQ_L_17actionD___asyn__($action $closure, $WORD $arg1);
$action deactQ_L_17actionD___deserialize__($action self, $Serial$state state);
extern struct deactQ_L_19procG_class deactQ_L_19procG_methods;
deactQ_L_19proc deactQ_L_19procG_new(int64_t, B_Show, deactQ_main);
$R deactQ_L_19procD___call__(deactQ_L_19proc L_self, $Cont C_cont);
extern struct deactQ_L_20actionG_class deactQ_L_20actionG_methods;
deactQ_L_20action deactQ_L_20actionG_new(B_Show, deactQ_main);
B_Msg deactQ_L_20actionD___asyn__(deactQ_L_20action L_self, B_int G_1);
extern struct $ContClass deactQ_L_21ContG_methods;
$R deactQ_L_21ContD___call__($Cont $closure, $WORD $result);
$Cont deactQ_L_21ContD___deserialize__($Cont self, $Serial$state state);
extern struct $Proc0Class deactQ_L_22procG_methods;
$R deactQ_L_22procD___call__($proc $closure, $Cont $continuation);
$proc deactQ_L_22procD___deserialize__($proc self, $Serial$state state);
extern B_ShowD_str deactQ_W_348module;
extern $ShowTuple deactQ_W_349module;
extern B_ShowD_int deactQ_W_1module;
extern B_Show deactQ_W_Apa_550;
extern $ShowTuple deactQ_W_445module;
ACTON_GC_CHECK_FIELDS(struct deactQ_L_9proc, deactQ_L_9procG_GCFIELDS, 1);
ACTON_GC_CHECK_FIELDS(struct deactQ_L_11proc, deactQ_L_11procG_GCFIELDS, 1);
ACTON_GC_CHECK_FIELDS(struct deactQ_L_19proc, deactQ_L_19procG_GCFIELDS, 1);
ACTON_GC_CHECK_FIELDS(struct deactQ_L_20action, deactQ_L_20actionG_GCFIELDS, 1);
ACTON_GC_CHECK_FIELDS(struct deactQ_Apa, deactQ_ApaG_GCFIELDS, 1);
ACTON_GC_CHECK_FIELDS(struct deactQ_Bepa, deactQ_BepaG_GCFIELDS, 1);
ACTON_GC_CHECK_FIELDS(struct deactQ_main, deactQ_mainG_GCFIELDS, 1);
ACTON_GC_CHECK_PARENT(struct deactQ_main, B_ActorG_GCFIELDS, mainD_deactD_envG_capture);
B_ShowD_str deactQ_W_348module;
$ShowTuple deactQ_W_349module;
B_ShowD_int deactQ_W_1module;
B_Show deactQ_W_Apa_550;
$ShowTuple deactQ_W_445module;
#line 7 "test/src/deact.act"
$R deactQ_L_1C_2cont ($action cb, $Cont C_cont, int64_t C_3res) {
    #line 7 "test/src/deact.act"
    int64_t C_1pre = C_3res;
    #line 7 "test/src/deact.act"
    int64_t v = C_1pre;
    #line 8 "test/src/deact.act"
    B_Msg m = ((B_Msg)((B_Msg (*) ($WORD, B_int))(($action)(cb))->$class->__asyn__)(cb, toB_int(2LL)));
    #line 9 "test/src/deact.act"
    int64_t N_1tmp = (((int64_t)(v * 10LL)));
    #line 9 "test/src/deact.act"
    return $R_CONT(C_cont, toB_int(N_1tmp));
}
$R deactQ_L_2ContD___call__($Cont $closure, $WORD $result) {
    deactQ_L_2Cont L_self = (deactQ_L_2Cont)$closure;
    B_int G_1 = (B_int)$result;
    $action cb = ($action)(((deactQ_L_2Cont)(L_self))->ref0);
    $Cont C_cont = ($Cont)(((deactQ_L_2Cont)(L_self))->ref1);
    return deactQ_L_1C_2cont(cb, C_cont, ((B_int)G_1)->val);
}
$Cont deactQ_L_2ContD___deserialize__($Cont self, $Serial$state state) {
    return $cont_restore(&deactQ_L_2ContG_methods, self, state);
}
struct $ContClass deactQ_L_2ContG_methods;
#line 15 "test/src/deact.act"
$R deactQ_L_3C_4cont (B_Show W_Apa_191, $Cont C_cont, B_NoneType C_5res) {
    #line 16 "test/src/deact.act"
    ((B_NoneType (*) (B_Show, B_tuple, B_str, B_str, bool, bool))B_print)(W_Apa_191, $NEWTUPLE(1, ((B_str)&deactQ_str$0)), (&ascii_char_strs[32]), (&ascii_char_strs[10]), false, false);
    return $R_CONT(C_cont, B_None);
}
$R deactQ_L_4ContD___call__($Cont $closure, $WORD $result) {
    deactQ_L_4Cont L_self = (deactQ_L_4Cont)$closure;
    B_NoneType G_1 = (B_NoneType)$result;
    B_Show W_Apa_191 = (B_Show)(((deactQ_L_4Cont)(L_self))->ref0);
    $Cont C_cont = ($Cont)(((deactQ_L_4Cont)(L_self))->ref1);
    return deactQ_L_3C_4cont(W_Apa_191, C_cont, G_1);
}
$Cont deactQ_L_4ContD___deserialize__($Cont self, $Serial$state state) {
    return $cont_restore(&deactQ_L_4ContG_methods, self, state);
}
struct $ContClass deactQ_L_4ContG_methods;
B_Msg deactQ_L_6actionD___asyn__($action $closure, $WORD $arg1) {
    deactQ_L_6action L_self = (deactQ_L_6action)$closure;
    B_int G_1 = (B_int)$arg1;
    deactQ_Apa L_5obj = (deactQ_Apa)(((deactQ_L_6action)(L_self))->ref0);
    return ((B_Msg)((B_Msg (*) ($WORD, int64_t))((deactQ_Apa)(L_5obj))->$class->notice)(L_5obj, ((B_int)G_1)->val));
}
$action deactQ_L_6actionD___deserialize__($action self, $Serial$state state) {
    return $action_r1_restore(&deactQ_L_6actionG_methods, self, state);
}
struct $Action1G_class deactQ_L_6actionG_methods;
$R deactQ_L_7procD___call__($proc $closure, $Cont $continuation) {
    deactQ_L_7proc L_self = (deactQ_L_7proc)$closure;
    $Cont C_cont = ($Cont)$continuation;
    deactQ_Apa self = (deactQ_Apa)(((deactQ_L_7proc)(L_self))->ref0);
    $action cb = ($action)(((deactQ_L_7proc)(L_self))->ref1);
    return (($R (*) ($WORD, $Cont, $action))((deactQ_Apa)(self))->$class->setupG_local)(self, C_cont, cb);
}
$proc deactQ_L_7procD___deserialize__($proc self, $Serial$state state) {
    return $proc0_restore(&deactQ_L_7procG_methods, self, state);
}
struct $Proc0Class deactQ_L_7procG_methods;
$R deactQ_L_8procD___call__($proc $closure, $Cont $continuation) {
    deactQ_L_8proc L_self = (deactQ_L_8proc)$closure;
    $Cont C_cont = ($Cont)$continuation;
    deactQ_Apa self = (deactQ_Apa)(((deactQ_L_8proc)(L_self))->ref0);
    $action cb = ($action)(((deactQ_L_8proc)(L_self))->ref1);
    return (($R (*) ($WORD, $Cont, $action))((deactQ_Apa)(self))->$class->computeG_local)(self, C_cont, cb);
}
$proc deactQ_L_8procD___deserialize__($proc self, $Serial$state state) {
    return $proc0_restore(&deactQ_L_8procG_methods, self, state);
}
struct $Proc0Class deactQ_L_8procG_methods;
$R deactQ_L_9procD___call__ (deactQ_L_9proc L_self, $Cont C_cont) {
    deactQ_Apa self = ((deactQ_L_9proc)(L_self))->self;
    int64_t i = ((int64_t)((deactQ_L_9proc)(L_self))->i);
    return (($R (*) ($WORD, $Cont, int64_t))((deactQ_Apa)(self))->$class->noticeG_local)(self, C_cont, i);
}
static const struct $ClosureField deactQ_L_9procD_fields[] = {
    {offsetof(struct deactQ_L_9proc, self), sizeof(((deactQ_L_9proc)0)->self), $CLOSURE_REF},
    {offsetof(struct deactQ_L_9proc, i), sizeof(((deactQ_L_9proc)0)->i), I64_ID},
};
static const struct $ClosureLayout deactQ_L_9procD_layout = {
    sizeof(struct deactQ_L_9proc), ($SerializableG_class)&deactQ_L_9procG_methods, deactQ_L_9procG_GCKIND, 2, deactQ_L_9procD_fields
};
void deactQ_L_9procD___serialize__(deactQ_L_9proc self, $Serial$state state) {
    $closure_serialize(self, &deactQ_L_9procD_layout, state);
}
deactQ_L_9proc deactQ_L_9procD___deserialize__(deactQ_L_9proc self, $Serial$state state) {
    return $closure_deserialize(self, &deactQ_L_9procD_layout, state);
}
deactQ_L_9proc deactQ_L_9procG_new(deactQ_Apa G_1, int64_t G_2) {
    deactQ_L_9proc $tmp = acton_new(sizeof(struct deactQ_L_9proc), &deactQ_L_9procG_methods, deactQ_L_9procG_GCKIND);
    $tmp->self = G_1;
    $tmp->i = G_2;
    return $tmp;
}
struct deactQ_L_9procG_class deactQ_L_9procG_methods;
$R deactQ_L_10procD___call__($proc $closure, $Cont $continuation) {
    deactQ_L_10proc L_self = (deactQ_L_10proc)$closure;
    $Cont C_cont = ($Cont)$continuation;
    deactQ_Apa self = (deactQ_Apa)(((deactQ_L_10proc)(L_self))->ref0);
    return (($R (*) ($WORD, $Cont))((deactQ_Apa)(self))->$class->__startup__G_local)(self, C_cont);
}
$proc deactQ_L_10procD___deserialize__($proc self, $Serial$state state) {
    return $proc0_restore(&deactQ_L_10procG_methods, self, state);
}
struct $Proc0Class deactQ_L_10procG_methods;
$R deactQ_L_11procD___call__ (deactQ_L_11proc L_self, $Cont C_cont) {
    deactQ_Bepa self = ((deactQ_L_11proc)(L_self))->self;
    int64_t i = ((int64_t)((deactQ_L_11proc)(L_self))->i);
    return (($R (*) ($WORD, $Cont, int64_t))((deactQ_Bepa)(self))->$class->callbackG_local)(self, C_cont, i);
}
_Static_assert($CLOSURE_FIELD_EQ(deactQ_L_11proc, self, deactQ_L_9proc, self) && $CLOSURE_FIELD_EQ(deactQ_L_11proc, i, deactQ_L_9proc, i), "Closure capture layout mismatch");
static const struct $ClosureLayout deactQ_L_11procD_layout = {
    sizeof(struct deactQ_L_11proc), ($SerializableG_class)&deactQ_L_11procG_methods, deactQ_L_11procG_GCKIND, 2, deactQ_L_9procD_fields
};
void deactQ_L_11procD___serialize__(deactQ_L_11proc self, $Serial$state state) {
    $closure_serialize(self, &deactQ_L_11procD_layout, state);
}
deactQ_L_11proc deactQ_L_11procD___deserialize__(deactQ_L_11proc self, $Serial$state state) {
    return $closure_deserialize(self, &deactQ_L_11procD_layout, state);
}
deactQ_L_11proc deactQ_L_11procG_new(deactQ_Bepa G_1, int64_t G_2) {
    deactQ_L_11proc $tmp = acton_new(sizeof(struct deactQ_L_11proc), &deactQ_L_11procG_methods, deactQ_L_11procG_GCKIND);
    $tmp->self = G_1;
    $tmp->i = G_2;
    return $tmp;
}
struct deactQ_L_11procG_class deactQ_L_11procG_methods;
$R deactQ_L_12procD___call__($proc $closure, $Cont $continuation) {
    deactQ_L_12proc L_self = (deactQ_L_12proc)$closure;
    $Cont C_cont = ($Cont)$continuation;
    deactQ_Bepa self = (deactQ_Bepa)(((deactQ_L_12proc)(L_self))->ref0);
    return (($R (*) ($WORD, $Cont))((deactQ_Bepa)(self))->$class->__startup__G_local)(self, C_cont);
}
$proc deactQ_L_12procD___deserialize__($proc self, $Serial$state state) {
    return $proc0_restore(&deactQ_L_12procG_methods, self, state);
}
struct $Proc0Class deactQ_L_12procG_methods;
#line 28 "test/src/deact.act"
$R deactQ_L_13myproc (B_Show W_Apa_455, deactQ_main self, $Cont C_cont, int64_t i) {
    #line 29 "test/src/deact.act"
    ((B_NoneType (*) (B_Show, B_tuple, B_str, B_str, bool, bool))B_print)(W_Apa_455, $NEWTUPLE(2, ((B_str)&deactQ_str$1), toB_int(i)), (&ascii_char_strs[32]), (&ascii_char_strs[10]), false, false);
    #line 30 "test/src/deact.act"
    if (i == 2LL) {
        #line 31 "test/src/deact.act"
        ((B_Msg (*) ($WORD, int64_t))((B_Env)(((deactQ_main)(self))->mainD_deactD_envG_capture))->$class->exit)(((deactQ_main)(self))->mainD_deactD_envG_capture, 0LL);
    }
    #line 32 "test/src/deact.act"
    return $R_CONT(C_cont, toB_int(i));
}
B_Msg deactQ_L_15actionD___asyn__($action $closure, $WORD $arg1) {
    deactQ_L_15action L_self = (deactQ_L_15action)$closure;
    B_int G_1 = (B_int)$arg1;
    deactQ_Apa L_14obj = (deactQ_Apa)(((deactQ_L_15action)(L_self))->ref0);
    return ((B_Msg)((B_Msg (*) ($WORD, int64_t))((deactQ_Apa)(L_14obj))->$class->notice)(L_14obj, ((B_int)G_1)->val));
}
$action deactQ_L_15actionD___deserialize__($action self, $Serial$state state) {
    return $action_r1_restore(&deactQ_L_15actionG_methods, self, state);
}
struct $Action1G_class deactQ_L_15actionG_methods;
B_Msg deactQ_L_17actionD___asyn__($action $closure, $WORD $arg1) {
    deactQ_L_17action L_self = (deactQ_L_17action)$closure;
    B_int G_1 = (B_int)$arg1;
    deactQ_Bepa L_16obj = (deactQ_Bepa)(((deactQ_L_17action)(L_self))->ref0);
    return ((B_Msg)((B_Msg (*) ($WORD, int64_t))((deactQ_Bepa)(L_16obj))->$class->callback)(L_16obj, ((B_int)G_1)->val));
}
$action deactQ_L_17actionD___deserialize__($action self, $Serial$state state) {
    return $action_r1_restore(&deactQ_L_17actionG_methods, self, state);
}
struct $Action1G_class deactQ_L_17actionG_methods;
$R deactQ_L_19procD___call__ (deactQ_L_19proc L_self, $Cont C_cont) {
    int64_t G_1 = ((int64_t)((deactQ_L_19proc)(L_self))->G_1);
    B_Show W_Apa_455 = ((deactQ_L_19proc)(L_self))->W_Apa_455;
    deactQ_main self = ((deactQ_L_19proc)(L_self))->self;
    return deactQ_L_13myproc(W_Apa_455, self, C_cont, G_1);
}
static const struct $ClosureField deactQ_L_19procD_fields[] = {
    {offsetof(struct deactQ_L_19proc, G_1), sizeof(((deactQ_L_19proc)0)->G_1), I64_ID},
    {offsetof(struct deactQ_L_19proc, W_Apa_455), sizeof(((deactQ_L_19proc)0)->W_Apa_455), $CLOSURE_REF},
    {offsetof(struct deactQ_L_19proc, self), sizeof(((deactQ_L_19proc)0)->self), $CLOSURE_REF},
};
static const struct $ClosureLayout deactQ_L_19procD_layout = {
    sizeof(struct deactQ_L_19proc), ($SerializableG_class)&deactQ_L_19procG_methods, deactQ_L_19procG_GCKIND, 3, deactQ_L_19procD_fields
};
void deactQ_L_19procD___serialize__(deactQ_L_19proc self, $Serial$state state) {
    $closure_serialize(self, &deactQ_L_19procD_layout, state);
}
deactQ_L_19proc deactQ_L_19procD___deserialize__(deactQ_L_19proc self, $Serial$state state) {
    return $closure_deserialize(self, &deactQ_L_19procD_layout, state);
}
deactQ_L_19proc deactQ_L_19procG_new(int64_t G_1, B_Show G_2, deactQ_main G_3) {
    deactQ_L_19proc $tmp = acton_new(sizeof(struct deactQ_L_19proc), &deactQ_L_19procG_methods, deactQ_L_19procG_GCKIND);
    $tmp->G_1 = G_1;
    $tmp->W_Apa_455 = G_2;
    $tmp->self = G_3;
    return $tmp;
}
struct deactQ_L_19procG_class deactQ_L_19procG_methods;
B_Msg deactQ_L_20actionD___asyn__ (deactQ_L_20action L_self, B_int G_1) {
    B_Show W_Apa_455 = ((deactQ_L_20action)(L_self))->W_Apa_455;
    deactQ_main self = ((deactQ_L_20action)(L_self))->self;
    return ((B_Msg)$ASYNC(((B_Actor)self), (($Cont)deactQ_L_19procG_new(((B_int)G_1)->val, W_Apa_455, self))));
}
static const struct $ClosureField deactQ_L_20actionD_fields[] = {
    {offsetof(struct deactQ_L_20action, W_Apa_455), sizeof(((deactQ_L_20action)0)->W_Apa_455), $CLOSURE_REF},
    {offsetof(struct deactQ_L_20action, self), sizeof(((deactQ_L_20action)0)->self), $CLOSURE_REF},
};
static const struct $ClosureLayout deactQ_L_20actionD_layout = {
    sizeof(struct deactQ_L_20action), ($SerializableG_class)&deactQ_L_20actionG_methods, deactQ_L_20actionG_GCKIND, 2, deactQ_L_20actionD_fields
};
void deactQ_L_20actionD___serialize__(deactQ_L_20action self, $Serial$state state) {
    $closure_serialize(self, &deactQ_L_20actionD_layout, state);
}
deactQ_L_20action deactQ_L_20actionD___deserialize__(deactQ_L_20action self, $Serial$state state) {
    return $closure_deserialize(self, &deactQ_L_20actionD_layout, state);
}
deactQ_L_20action deactQ_L_20actionG_new(B_Show G_1, deactQ_main G_2) {
    deactQ_L_20action $tmp = acton_new(sizeof(struct deactQ_L_20action), &deactQ_L_20actionG_methods, deactQ_L_20actionG_GCKIND);
    $tmp->W_Apa_455 = G_1;
    $tmp->self = G_2;
    return $tmp;
}
struct deactQ_L_20actionG_class deactQ_L_20actionG_methods;
#line 38 "test/src/deact.act"
$R deactQ_L_18C_6cont (B_Show W_Apa_455, deactQ_Apa a, deactQ_main self, B_Show W_Apa_397, $Cont C_cont, int64_t C_7res) {
    #line 38 "test/src/deact.act"
    int64_t r = C_7res;
    #line 39 "test/src/deact.act"
    ((B_NoneType (*) (B_Show, B_tuple, B_str, B_str, bool, bool))B_print)(W_Apa_455, $NEWTUPLE(2, ((B_str)&deactQ_str$2), toB_int(r)), (&ascii_char_strs[32]), (&ascii_char_strs[10]), false, false);
    #line 40 "test/src/deact.act"
    ((B_Msg (*) ($WORD, $action))((deactQ_Apa)(a))->$class->compute)(a, (($action)deactQ_L_20actionG_new(W_Apa_455, self)));
    #line 41 "test/src/deact.act"
    ((B_NoneType (*) (B_Show, B_tuple, B_str, B_str, bool, bool))B_print)(W_Apa_397, $NEWTUPLE(1, ((B_str)&deactQ_str$3)), (&ascii_char_strs[32]), (&ascii_char_strs[10]), false, false);
    return $R_CONT(C_cont, B_None);
}
$R deactQ_L_21ContD___call__($Cont $closure, $WORD $result) {
    deactQ_L_21Cont L_self = (deactQ_L_21Cont)$closure;
    B_int G_1 = (B_int)$result;
    B_Show W_Apa_455 = (B_Show)(((deactQ_L_21Cont)(L_self))->ref0);
    deactQ_Apa a = (deactQ_Apa)(((deactQ_L_21Cont)(L_self))->ref1);
    deactQ_main self = (deactQ_main)(((deactQ_L_21Cont)(L_self))->ref2);
    B_Show W_Apa_397 = (B_Show)(((deactQ_L_21Cont)(L_self))->ref3);
    $Cont C_cont = ($Cont)(((deactQ_L_21Cont)(L_self))->ref4);
    return deactQ_L_18C_6cont(W_Apa_455, a, self, W_Apa_397, C_cont, ((B_int)G_1)->val);
}
$Cont deactQ_L_21ContD___deserialize__($Cont self, $Serial$state state) {
    return $cont_restore(&deactQ_L_21ContG_methods, self, state);
}
struct $ContClass deactQ_L_21ContG_methods;
$R deactQ_L_22procD___call__($proc $closure, $Cont $continuation) {
    deactQ_L_22proc L_self = (deactQ_L_22proc)$closure;
    $Cont C_cont = ($Cont)$continuation;
    deactQ_main self = (deactQ_main)(((deactQ_L_22proc)(L_self))->ref0);
    return (($R (*) ($WORD, $Cont))((deactQ_main)(self))->$class->__startup__G_local)(self, C_cont);
}
$proc deactQ_L_22procD___deserialize__($proc self, $Serial$state state) {
    return $proc0_restore(&deactQ_L_22procG_methods, self, state);
}
struct $Proc0Class deactQ_L_22procG_methods;
#line 1 "test/src/deact.act"
B_NoneType deactQ_ApaD___init__ (deactQ_Apa self) {
    ((B_NoneType (*) (B_Actor))B_ActorG_methods.__init__)(acton_wbar_object(((B_Actor)self), sizeof(struct B_Actor)));
    ((B_Actor)self);
    return B_None;
}
#line 2 "test/src/deact.act"
$R deactQ_ApaD_setupG_local (deactQ_Apa self, $Cont C_cont, $action cb) {
    B_Show W_Apa_52 = (B_Show)B_ShowD_strG_witness;
    B_Show W_Apa_10 = ((B_Show)deactQ_W_349module);
    #line 3 "test/src/deact.act"
    ((B_NoneType (*) (B_Show, B_tuple, B_str, B_str, bool, bool))B_print)(W_Apa_10, $NEWTUPLE(1, ((B_str)&deactQ_str$4)), (&ascii_char_strs[32]), (&ascii_char_strs[10]), false, false);
    #line 4 "test/src/deact.act"
    ((B_Msg (*) ($WORD, B_int))(($action)(cb))->$class->__asyn__)(cb, toB_int(0LL));
    return $R_CONT(C_cont, B_None);
}
#line 5 "test/src/deact.act"
$R deactQ_ApaD_computeG_local (deactQ_Apa self, $Cont C_cont, $action cb) {
    B_Show W_Apa_128 = (B_Show)B_ShowD_strG_witness;
    B_Show W_Apa_55 = ((B_Show)deactQ_W_349module);
    #line 6 "test/src/deact.act"
    ((B_NoneType (*) (B_Show, B_tuple, B_str, B_str, bool, bool))B_print)(W_Apa_55, $NEWTUPLE(1, ((B_str)&deactQ_str$5)), (&ascii_char_strs[32]), (&ascii_char_strs[10]), false, false);
    #line 7 "test/src/deact.act"
    $action N_function = cb;
    #line 7 "test/src/deact.act"
    return $AWAIT((($Cont)((deactQ_L_2Cont)$Cont_R2_new(&deactQ_L_2ContG_methods, cb, C_cont))), ((B_Msg)((B_Msg (*) ($WORD, B_int))(($action)(N_function))->$class->__asyn__)(N_function, toB_int(1LL))));
}
#line 10 "test/src/deact.act"
$R deactQ_ApaD_noticeG_local (deactQ_Apa self, $Cont C_cont, int64_t i) {
    B_Show W_Apa_164 = (B_Show)B_ShowD_strG_witness;
    B_Show W_Apa_131 = ((B_Show)deactQ_W_349module);
    #line 11 "test/src/deact.act"
    ((B_NoneType (*) (B_Show, B_tuple, B_str, B_str, bool, bool))B_print)(W_Apa_131, $NEWTUPLE(1, ((B_str)&deactQ_str$6)), (&ascii_char_strs[32]), (&ascii_char_strs[10]), false, false);
    #line 12 "test/src/deact.act"
    int64_t N_2tmp = (((int64_t)(i + 1LL)));
    #line 12 "test/src/deact.act"
    return $R_CONT(C_cont, toB_int(N_2tmp));
}
#line 14 "test/src/deact.act"
$R deactQ_ApaD___startup__G_local (deactQ_Apa self, $Cont C_cont) {
    B_Show W_Apa_223 = (B_Show)B_ShowD_strG_witness;
    B_Show W_Apa_191 = ((B_Show)deactQ_W_349module);
    #line 15 "test/src/deact.act"
    return (($R (*) ($WORD, $Cont, $action))((deactQ_Apa)(self))->$class->setupG_local)(self, $SKIPRES((($Cont)((deactQ_L_4Cont)$Cont_R2_new(&deactQ_L_4ContG_methods, W_Apa_191, C_cont)))), (($action)((deactQ_L_6action)$Action_R1_new(&deactQ_L_6actionG_methods, self))));
}
#line 2 "test/src/deact.act"
B_Msg deactQ_ApaD_setup (deactQ_Apa self, $action cb) {
    return $ASYNC(((B_Actor)self), (($Cont)((deactQ_L_7proc)$Proc0_R2_new(&deactQ_L_7procG_methods, self, cb))));
}
#line 5 "test/src/deact.act"
B_Msg deactQ_ApaD_compute (deactQ_Apa self, $action cb) {
    return ((B_Msg)$ASYNC(((B_Actor)self), (($Cont)((deactQ_L_8proc)$Proc0_R2_new(&deactQ_L_8procG_methods, self, cb)))));
}
#line 10 "test/src/deact.act"
B_Msg deactQ_ApaD_notice (deactQ_Apa self, int64_t i) {
    return ((B_Msg)$ASYNC(((B_Actor)self), (($Cont)deactQ_L_9procG_new(self, i))));
}
#line 14 "test/src/deact.act"
B_Msg deactQ_ApaD___startup__ (deactQ_Apa self) {
    return $ASYNC(((B_Actor)self), (($Cont)((deactQ_L_10proc)$Proc0_R1_new(&deactQ_L_10procG_methods, self))));
}
void deactQ_ApaD___serialize__ (deactQ_Apa self, $Serial$state state) {
    B_ActorG_methods.__serialize__((B_Actor)self, state);
}
deactQ_Apa deactQ_ApaD___deserialize__ (deactQ_Apa self, $Serial$state state) {
    $WORD $tmp;
    if (!self) {
        self = acton_new(sizeof(struct deactQ_Apa), &deactQ_ApaG_methods, deactQ_ApaG_GCKIND);
        if (!state) {
            return self;
        }
        $DREGISTER(self, state);
    }
    B_ActorG_methods.__deserialize__((B_Actor)self, state);
    return self;
}
void deactQ_ApaD_GCfinalizer (void *obj, void *cdata) {
    deactQ_Apa self = (deactQ_Apa)obj;
    self->$class->__cleanup__(self);
}
deactQ_Apa deactQ_ApaG_new() {
    deactQ_Apa $tmp = acton_new(sizeof(struct deactQ_Apa), &deactQ_ApaG_methods, deactQ_ApaG_GCKIND);
    deactQ_ApaG_methods.__init__($tmp);
    return $tmp;
}
struct deactQ_ApaG_class deactQ_ApaG_methods;
#line 18 "test/src/deact.act"
B_NoneType deactQ_BepaD___init__ (deactQ_Bepa self) {
    ((B_NoneType (*) (B_Actor))B_ActorG_methods.__init__)(acton_wbar_object(((B_Actor)self), sizeof(struct B_Actor)));
    ((B_Actor)self);
    return B_None;
}
#line 19 "test/src/deact.act"
$R deactQ_BepaD_callbackG_local (deactQ_Bepa self, $Cont C_cont, int64_t i) {
    B_Show W_Apa_274 = (B_Show)B_ShowD_strG_witness;
    B_Show W_Apa_239 = ((B_Show)deactQ_W_445module);
    #line 20 "test/src/deact.act"
    ((B_NoneType (*) (B_Show, B_tuple, B_str, B_str, bool, bool))B_print)(W_Apa_239, $NEWTUPLE(2, ((B_str)&deactQ_str$7), toB_int(i)), (&ascii_char_strs[32]), (&ascii_char_strs[10]), false, false);
    #line 21 "test/src/deact.act"
    int64_t N_5tmp = (((int64_t)(i + 1LL)));
    #line 21 "test/src/deact.act"
    return $R_CONT(C_cont, toB_int(N_5tmp));
}
#line 23 "test/src/deact.act"
$R deactQ_BepaD___startup__G_local (deactQ_Bepa self, $Cont C_cont) {
    B_Show W_Apa_304 = (B_Show)B_ShowD_strG_witness;
    B_Show W_Apa_278 = ((B_Show)deactQ_W_349module);
    #line 24 "test/src/deact.act"
    ((B_NoneType (*) (B_Show, B_tuple, B_str, B_str, bool, bool))B_print)(W_Apa_278, $NEWTUPLE(1, ((B_str)&deactQ_str$8)), (&ascii_char_strs[32]), (&ascii_char_strs[10]), false, false);
    return $R_CONT(C_cont, B_None);
}
#line 19 "test/src/deact.act"
B_Msg deactQ_BepaD_callback (deactQ_Bepa self, int64_t i) {
    return ((B_Msg)$ASYNC(((B_Actor)self), (($Cont)deactQ_L_11procG_new(self, i))));
}
#line 23 "test/src/deact.act"
B_Msg deactQ_BepaD___startup__ (deactQ_Bepa self) {
    return $ASYNC(((B_Actor)self), (($Cont)((deactQ_L_12proc)$Proc0_R1_new(&deactQ_L_12procG_methods, self))));
}
void deactQ_BepaD___serialize__ (deactQ_Bepa self, $Serial$state state) {
    B_ActorG_methods.__serialize__((B_Actor)self, state);
}
deactQ_Bepa deactQ_BepaD___deserialize__ (deactQ_Bepa self, $Serial$state state) {
    $WORD $tmp;
    if (!self) {
        self = acton_new(sizeof(struct deactQ_Bepa), &deactQ_BepaG_methods, deactQ_BepaG_GCKIND);
        if (!state) {
            return self;
        }
        $DREGISTER(self, state);
    }
    B_ActorG_methods.__deserialize__((B_Actor)self, state);
    return self;
}
void deactQ_BepaD_GCfinalizer (void *obj, void *cdata) {
    deactQ_Bepa self = (deactQ_Bepa)obj;
    self->$class->__cleanup__(self);
}
deactQ_Bepa deactQ_BepaG_new() {
    deactQ_Bepa $tmp = acton_new(sizeof(struct deactQ_Bepa), &deactQ_BepaG_methods, deactQ_BepaG_GCKIND);
    deactQ_BepaG_methods.__init__($tmp);
    return $tmp;
}
struct deactQ_BepaG_class deactQ_BepaG_methods;
#line 26 "test/src/deact.act"
B_NoneType deactQ_mainD___init__ (deactQ_main self, B_Env env) {
    ACTON_STORE_ATTR(((deactQ_main)(self)), mainD_deactD_envG_capture, env);
    ((B_NoneType (*) (B_Actor))B_ActorG_methods.__init__)(acton_wbar_object(((B_Actor)self), sizeof(struct B_Actor)));
    ((B_Actor)self);
    return B_None;
}
#line 27 "test/src/deact.act"
$R deactQ_mainD___startup__G_local (deactQ_main self, $Cont C_cont) {
    B_Show W_Apa_549 = (B_Show)B_ShowD_strG_witness;
    B_Show W_Apa_455 = ((B_Show)deactQ_W_445module);
    B_Show W_Apa_397 = ((B_Show)deactQ_W_349module);
    #line 33 "test/src/deact.act"
    deactQ_Apa a = deactQ_ApaG_newact();
    #line 34 "test/src/deact.act"
    deactQ_Bepa b = deactQ_BepaG_newact();
    #line 35 "test/src/deact.act"
    ((B_NoneType (*) (B_Show, B_tuple, B_str, B_str, bool, bool))B_print)(W_Apa_397, $NEWTUPLE(1, ((B_str)&deactQ_str$9)), (&ascii_char_strs[32]), (&ascii_char_strs[10]), false, false);
    #line 36 "test/src/deact.act"
    ((B_Msg (*) ($WORD, $action))((deactQ_Apa)(a))->$class->setup)(a, (($action)((deactQ_L_15action)$Action_R1_new(&deactQ_L_15actionG_methods, a))));
    #line 37 "test/src/deact.act"
    B_Msg x = ((B_Msg (*) ($WORD, $action))((deactQ_Apa)(a))->$class->compute)(a, (($action)((deactQ_L_17action)$Action_R1_new(&deactQ_L_17actionG_methods, b))));
    #line 38 "test/src/deact.act"
    return $AWAIT((($Cont)((deactQ_L_21Cont)$Cont_R5_new(&deactQ_L_21ContG_methods, W_Apa_455, a, self, W_Apa_397, C_cont))), x);
}
#line 27 "test/src/deact.act"
B_Msg deactQ_mainD___startup__ (deactQ_main self) {
    return $ASYNC(((B_Actor)self), (($Cont)((deactQ_L_22proc)$Proc0_R1_new(&deactQ_L_22procG_methods, self))));
}
void deactQ_mainD___serialize__ (deactQ_main self, $Serial$state state) {
    B_ActorG_methods.__serialize__((B_Actor)self, state);
    $step_serialize(self->mainD_deactD_envG_capture, state);
}
deactQ_main deactQ_mainD___deserialize__ (deactQ_main self, $Serial$state state) {
    $WORD $tmp;
    if (!self) {
        self = acton_new(sizeof(struct deactQ_main), &deactQ_mainG_methods, deactQ_mainG_GCKIND);
        if (!state) {
            return self;
        }
        $DREGISTER(self, state);
    }
    B_ActorG_methods.__deserialize__((B_Actor)self, state);
    ACTON_STORE_ATTR(self, mainD_deactD_envG_capture, $step_deserialize(state));
    return self;
}
void deactQ_mainD_GCfinalizer (void *obj, void *cdata) {
    deactQ_main self = (deactQ_main)obj;
    self->$class->__cleanup__(self);
}
deactQ_main deactQ_mainG_new(B_Env G_1) {
    deactQ_main $tmp = acton_new(sizeof(struct deactQ_main), &deactQ_mainG_methods, deactQ_mainG_GCKIND);
    deactQ_mainG_methods.__init__($tmp, G_1);
    return $tmp;
}
struct deactQ_mainG_class deactQ_mainG_methods;
#line 1 "test/src/deact.act"
deactQ_Apa deactQ_ApaG_newact () {
    B_Actor N_construction_parent = $ConstructionBegin();
    deactQ_Apa G_act;
    {
        struct JumpBuf $frame;
        if ($PUSH(&$frame)) {
            G_act = $NEWACTOR(deactQ_Apa);
            $ConstructionEnter(((B_Actor)G_act));
            if ((void*)G_act->$class->__cleanup__ != (void*)B_ActorD___cleanup__) $InstallFinalizer(G_act, deactQ_ApaD_GCfinalizer);
            ((B_NoneType (*) ($WORD))((deactQ_Apa)(G_act))->$class->__init__)(G_act);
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
#line 18 "test/src/deact.act"
deactQ_Bepa deactQ_BepaG_newact () {
    B_Actor N_construction_parent = $ConstructionBegin();
    deactQ_Bepa G_act;
    {
        struct JumpBuf $frame;
        if ($PUSH(&$frame)) {
            G_act = $NEWACTOR(deactQ_Bepa);
            $ConstructionEnter(((B_Actor)G_act));
            if ((void*)G_act->$class->__cleanup__ != (void*)B_ActorD___cleanup__) $InstallFinalizer(G_act, deactQ_BepaD_GCfinalizer);
            ((B_NoneType (*) ($WORD))((deactQ_Bepa)(G_act))->$class->__init__)(G_act);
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
#line 26 "test/src/deact.act"
deactQ_main deactQ_mainG_newact (B_Env env) {
    B_Actor N_construction_parent = $ConstructionBegin();
    deactQ_main G_act;
    {
        struct JumpBuf $frame;
        if ($PUSH(&$frame)) {
            G_act = $NEWACTOR(deactQ_main);
            $ConstructionEnter(((B_Actor)G_act));
            if ((void*)G_act->$class->__cleanup__ != (void*)B_ActorD___cleanup__) $InstallFinalizer(G_act, deactQ_mainD_GCfinalizer);
            ((B_NoneType (*) ($WORD, B_Env))((deactQ_main)(G_act))->$class->__init__)(G_act, env);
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
static void deactQ___init__$g0 () {
    deactQ_W_348module = (B_ShowD_str)B_ShowD_strG_witness;
    deactQ_W_349module = $ShowTupleG_new(((B_tuple)((B_tuple)$NEWTUPLE(1, deactQ_W_348module))));
    deactQ_W_1module = (B_ShowD_int)B_ShowD_intG_witness;
    deactQ_W_Apa_550 = ((B_Show)deactQ_W_1module);
    deactQ_W_445module = $ShowTupleG_new(((B_tuple)((B_tuple)$NEWTUPLE(2, deactQ_W_348module, deactQ_W_1module))));
}
int deactQ_done$ = 0;
void deactQ___init__ () {
    if (deactQ_done$) return;
    deactQ_done$ = 1;
    $cont_class_init(&deactQ_L_2ContG_methods, "deactQ_L_2Cont", &$Cont_R2_shape, deactQ_L_2ContD___call__, deactQ_L_2ContD___deserialize__);
    ACTON_GC_DESCRIBE(&deactQ_L_2ContG_methods.methods, struct $Cont_R2, $Cont_R2G_GCFIELDS);
    $cont_class_init(&deactQ_L_4ContG_methods, "deactQ_L_4Cont", &$Cont_R2_shape, deactQ_L_4ContD___call__, deactQ_L_4ContD___deserialize__);
    ACTON_GC_DESCRIBE(&deactQ_L_4ContG_methods.methods, struct $Cont_R2, $Cont_R2G_GCFIELDS);
    $action1_class_init(&deactQ_L_6actionG_methods, "deactQ_L_6action", deactQ_L_6actionD___asyn__, deactQ_L_6actionD___deserialize__);
    ACTON_GC_DESCRIBE(&deactQ_L_6actionG_methods, struct $Action_R1, $Action_R1G_GCFIELDS);
    $proc0_class_init(&deactQ_L_7procG_methods, "deactQ_L_7proc", &$Proc0_R2_shape, deactQ_L_7procD___call__, deactQ_L_7procD___deserialize__);
    ACTON_GC_DESCRIBE(&deactQ_L_7procG_methods.methods, struct $Proc0_R2, $Proc0_R2G_GCFIELDS);
    $proc0_class_init(&deactQ_L_8procG_methods, "deactQ_L_8proc", &$Proc0_R2_shape, deactQ_L_8procD___call__, deactQ_L_8procD___deserialize__);
    ACTON_GC_DESCRIBE(&deactQ_L_8procG_methods.methods, struct $Proc0_R2, $Proc0_R2G_GCFIELDS);
    {
        deactQ_L_9procG_methods.$name = "deactQ_L_9proc";
        ACTON_GC_DESCRIBE(&deactQ_L_9procG_methods, struct deactQ_L_9proc, deactQ_L_9procG_GCFIELDS);
        deactQ_L_9procG_methods.$superclass = ($SuperG_class)&$procG_methods;
        deactQ_L_9procG_methods.__init__ = NULL;
        deactQ_L_9procG_methods.__call__ = ($R (*) (deactQ_L_9proc, $Cont))deactQ_L_9procD___call__;
        deactQ_L_9procG_methods.__serialize__ = deactQ_L_9procD___serialize__;
        deactQ_L_9procG_methods.__deserialize__ = deactQ_L_9procD___deserialize__;
        $register(&deactQ_L_9procG_methods);
    }
    $proc0_class_init(&deactQ_L_10procG_methods, "deactQ_L_10proc", &$Proc0_R1_shape, deactQ_L_10procD___call__, deactQ_L_10procD___deserialize__);
    ACTON_GC_DESCRIBE(&deactQ_L_10procG_methods.methods, struct $Proc0_R1, $Proc0_R1G_GCFIELDS);
    {
        deactQ_L_11procG_methods.$name = "deactQ_L_11proc";
        ACTON_GC_DESCRIBE(&deactQ_L_11procG_methods, struct deactQ_L_11proc, deactQ_L_11procG_GCFIELDS);
        deactQ_L_11procG_methods.$superclass = ($SuperG_class)&$procG_methods;
        deactQ_L_11procG_methods.__init__ = NULL;
        deactQ_L_11procG_methods.__call__ = ($R (*) (deactQ_L_11proc, $Cont))deactQ_L_11procD___call__;
        deactQ_L_11procG_methods.__serialize__ = deactQ_L_11procD___serialize__;
        deactQ_L_11procG_methods.__deserialize__ = deactQ_L_11procD___deserialize__;
        $register(&deactQ_L_11procG_methods);
    }
    $proc0_class_init(&deactQ_L_12procG_methods, "deactQ_L_12proc", &$Proc0_R1_shape, deactQ_L_12procD___call__, deactQ_L_12procD___deserialize__);
    ACTON_GC_DESCRIBE(&deactQ_L_12procG_methods.methods, struct $Proc0_R1, $Proc0_R1G_GCFIELDS);
    $action1_class_init(&deactQ_L_15actionG_methods, "deactQ_L_15action", deactQ_L_15actionD___asyn__, deactQ_L_15actionD___deserialize__);
    ACTON_GC_DESCRIBE(&deactQ_L_15actionG_methods, struct $Action_R1, $Action_R1G_GCFIELDS);
    $action1_class_init(&deactQ_L_17actionG_methods, "deactQ_L_17action", deactQ_L_17actionD___asyn__, deactQ_L_17actionD___deserialize__);
    ACTON_GC_DESCRIBE(&deactQ_L_17actionG_methods, struct $Action_R1, $Action_R1G_GCFIELDS);
    {
        deactQ_L_19procG_methods.$name = "deactQ_L_19proc";
        ACTON_GC_DESCRIBE(&deactQ_L_19procG_methods, struct deactQ_L_19proc, deactQ_L_19procG_GCFIELDS);
        deactQ_L_19procG_methods.$superclass = ($SuperG_class)&$procG_methods;
        deactQ_L_19procG_methods.__init__ = NULL;
        deactQ_L_19procG_methods.__call__ = ($R (*) (deactQ_L_19proc, $Cont))deactQ_L_19procD___call__;
        deactQ_L_19procG_methods.__serialize__ = deactQ_L_19procD___serialize__;
        deactQ_L_19procG_methods.__deserialize__ = deactQ_L_19procD___deserialize__;
        $register(&deactQ_L_19procG_methods);
    }
    {
        deactQ_L_20actionG_methods.$name = "deactQ_L_20action";
        ACTON_GC_DESCRIBE(&deactQ_L_20actionG_methods, struct deactQ_L_20action, deactQ_L_20actionG_GCFIELDS);
        deactQ_L_20actionG_methods.$superclass = ($SuperG_class)&$actionG_methods;
        deactQ_L_20actionG_methods.__init__ = NULL;
        deactQ_L_20actionG_methods.__asyn__ = (B_Msg (*) (deactQ_L_20action, B_int))deactQ_L_20actionD___asyn__;
        deactQ_L_20actionG_methods.__serialize__ = deactQ_L_20actionD___serialize__;
        deactQ_L_20actionG_methods.__deserialize__ = deactQ_L_20actionD___deserialize__;
        $register(&deactQ_L_20actionG_methods);
    }
    $cont_class_init(&deactQ_L_21ContG_methods, "deactQ_L_21Cont", &$Cont_R5_shape, deactQ_L_21ContD___call__, deactQ_L_21ContD___deserialize__);
    ACTON_GC_DESCRIBE(&deactQ_L_21ContG_methods.methods, struct $Cont_R5, $Cont_R5G_GCFIELDS);
    $proc0_class_init(&deactQ_L_22procG_methods, "deactQ_L_22proc", &$Proc0_R1_shape, deactQ_L_22procD___call__, deactQ_L_22procD___deserialize__);
    ACTON_GC_DESCRIBE(&deactQ_L_22procG_methods.methods, struct $Proc0_R1, $Proc0_R1G_GCFIELDS);
    {
        deactQ_ApaG_methods.$name = "deactQ_Apa";
        ACTON_GC_DESCRIBE(&deactQ_ApaG_methods, struct deactQ_Apa, deactQ_ApaG_GCFIELDS);
        deactQ_ApaG_methods.$superclass = ($SuperG_class)&B_ActorG_methods;
        deactQ_ApaG_methods.__resume__ = (B_NoneType (*) (deactQ_Apa))B_ActorG_methods.__resume__;
        deactQ_ApaG_methods.__cleanup__ = (B_NoneType (*) (deactQ_Apa))B_ActorG_methods.__cleanup__;
        deactQ_ApaG_methods.__init__ = (B_NoneType (*) (deactQ_Apa))deactQ_ApaD___init__;
        deactQ_ApaG_methods.setupG_local = ($R (*) (deactQ_Apa, $Cont, $action))deactQ_ApaD_setupG_local;
        deactQ_ApaG_methods.computeG_local = ($R (*) (deactQ_Apa, $Cont, $action))deactQ_ApaD_computeG_local;
        deactQ_ApaG_methods.noticeG_local = ($R (*) (deactQ_Apa, $Cont, int64_t))deactQ_ApaD_noticeG_local;
        deactQ_ApaG_methods.__startup__G_local = ($R (*) (deactQ_Apa, $Cont))deactQ_ApaD___startup__G_local;
        deactQ_ApaG_methods.setup = (B_Msg (*) (deactQ_Apa, $action))deactQ_ApaD_setup;
        deactQ_ApaG_methods.compute = (B_Msg (*) (deactQ_Apa, $action))deactQ_ApaD_compute;
        deactQ_ApaG_methods.notice = (B_Msg (*) (deactQ_Apa, int64_t))deactQ_ApaD_notice;
        deactQ_ApaG_methods.__startup__ = (B_Msg (*) (deactQ_Apa))deactQ_ApaD___startup__;
        deactQ_ApaG_methods.__serialize__ = deactQ_ApaD___serialize__;
        deactQ_ApaG_methods.__deserialize__ = deactQ_ApaD___deserialize__;
        $register(&deactQ_ApaG_methods);
    }
    {
        deactQ_BepaG_methods.$name = "deactQ_Bepa";
        ACTON_GC_DESCRIBE(&deactQ_BepaG_methods, struct deactQ_Bepa, deactQ_BepaG_GCFIELDS);
        deactQ_BepaG_methods.$superclass = ($SuperG_class)&B_ActorG_methods;
        deactQ_BepaG_methods.__resume__ = (B_NoneType (*) (deactQ_Bepa))B_ActorG_methods.__resume__;
        deactQ_BepaG_methods.__cleanup__ = (B_NoneType (*) (deactQ_Bepa))B_ActorG_methods.__cleanup__;
        deactQ_BepaG_methods.__init__ = (B_NoneType (*) (deactQ_Bepa))deactQ_BepaD___init__;
        deactQ_BepaG_methods.callbackG_local = ($R (*) (deactQ_Bepa, $Cont, int64_t))deactQ_BepaD_callbackG_local;
        deactQ_BepaG_methods.__startup__G_local = ($R (*) (deactQ_Bepa, $Cont))deactQ_BepaD___startup__G_local;
        deactQ_BepaG_methods.callback = (B_Msg (*) (deactQ_Bepa, int64_t))deactQ_BepaD_callback;
        deactQ_BepaG_methods.__startup__ = (B_Msg (*) (deactQ_Bepa))deactQ_BepaD___startup__;
        deactQ_BepaG_methods.__serialize__ = deactQ_BepaD___serialize__;
        deactQ_BepaG_methods.__deserialize__ = deactQ_BepaD___deserialize__;
        $register(&deactQ_BepaG_methods);
    }
    {
        deactQ_mainG_methods.$name = "deactQ_main";
        ACTON_GC_DESCRIBE(&deactQ_mainG_methods, struct deactQ_main, deactQ_mainG_GCFIELDS);
        deactQ_mainG_methods.$superclass = ($SuperG_class)&B_ActorG_methods;
        deactQ_mainG_methods.__resume__ = (B_NoneType (*) (deactQ_main))B_ActorG_methods.__resume__;
        deactQ_mainG_methods.__cleanup__ = (B_NoneType (*) (deactQ_main))B_ActorG_methods.__cleanup__;
        deactQ_mainG_methods.__init__ = (B_NoneType (*) (deactQ_main, B_Env))deactQ_mainD___init__;
        deactQ_mainG_methods.__startup__G_local = ($R (*) (deactQ_main, $Cont))deactQ_mainD___startup__G_local;
        deactQ_mainG_methods.__startup__ = (B_Msg (*) (deactQ_main))deactQ_mainD___startup__;
        deactQ_mainG_methods.__serialize__ = deactQ_mainD___serialize__;
        deactQ_mainG_methods.__deserialize__ = deactQ_mainD___deserialize__;
        $register(&deactQ_mainG_methods);
    }
    deactQ___init__$g0();
}