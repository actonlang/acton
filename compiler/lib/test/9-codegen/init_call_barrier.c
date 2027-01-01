/* Acton impl hash: test-hash */
#include "rts/common.h"
#include "out/types/init_call_barrier.h"
typedef struct $Cont_R1 *init_call_barrierQ_L_2Cont;
typedef struct $Cont_R1 *init_call_barrierQ_L_5Cont;
typedef struct $Cont_R2 *init_call_barrierQ_L_6Cont;
$R init_call_barrierQ_L_1C_1cont ($Cont, B_NoneType);
$R init_call_barrierQ_L_4C_5cont ($Cont, B_NoneType);
$R init_call_barrierQ_L_3C_3cont ($Cont, init_call_barrierQ_Later, B_NoneType);
extern struct $ContClass init_call_barrierQ_L_2ContG_methods;
$R init_call_barrierQ_L_2ContD___call__($Cont $closure, $WORD $result);
$Cont init_call_barrierQ_L_2ContD___deserialize__($Cont self, $Serial$state state);
extern struct $ContClass init_call_barrierQ_L_5ContG_methods;
$R init_call_barrierQ_L_5ContD___call__($Cont $closure, $WORD $result);
$Cont init_call_barrierQ_L_5ContD___deserialize__($Cont self, $Serial$state state);
extern struct $ContClass init_call_barrierQ_L_6ContG_methods;
$R init_call_barrierQ_L_6ContD___call__($Cont $closure, $WORD $result);
$Cont init_call_barrierQ_L_6ContD___deserialize__($Cont self, $Serial$state state);
typedef struct $Cont_R1 *init_call_barrierQ_L_8Cont;
$R init_call_barrierQ_L_7C_7cont ($Cont, B_NoneType);
extern struct $ContClass init_call_barrierQ_L_8ContG_methods;
$R init_call_barrierQ_L_8ContD___call__($Cont $closure, $WORD $result);
$Cont init_call_barrierQ_L_8ContD___deserialize__($Cont self, $Serial$state state);
ACTON_GC_CHECK_FIELDS(struct init_call_barrierQ_Base, init_call_barrierQ_BaseG_GCFIELDS, 1);
ACTON_GC_CHECK_FIELDS(struct init_call_barrierQ_Derived, init_call_barrierQ_DerivedG_GCFIELDS, 1);
ACTON_GC_CHECK_FIELDS(struct init_call_barrierQ_Later, init_call_barrierQ_LaterG_GCFIELDS, 1);
ACTON_GC_CHECK_FIELDS(struct init_call_barrierQ_Renew, init_call_barrierQ_RenewG_GCFIELDS, 1);
#line 8 "test/src/init_call_barrier.act"
$R init_call_barrierQ_step ($Cont C_cont) {
    #line 9 "test/src/init_call_barrier.act"
    return $R_CONT(C_cont, B_None);
}
#line 17 "test/src/init_call_barrier.act"
$R init_call_barrierQ_L_1C_1cont ($Cont C_cont, B_NoneType C_2res) {
    return $R_CONT(C_cont, B_None);
}
$R init_call_barrierQ_L_2ContD___call__($Cont $closure, $WORD $result) {
    init_call_barrierQ_L_2Cont L_self = (init_call_barrierQ_L_2Cont)$closure;
    B_NoneType G_1 = (B_NoneType)$result;
    $Cont C_cont = ($Cont)(((init_call_barrierQ_L_2Cont)(L_self))->ref0);
    return init_call_barrierQ_L_1C_1cont(C_cont, G_1);
}
$Cont init_call_barrierQ_L_2ContD___deserialize__($Cont self, $Serial$state state) {
    return $cont_restore(&init_call_barrierQ_L_2ContG_methods, self, state);
}
struct $ContClass init_call_barrierQ_L_2ContG_methods;
#line 22 "test/src/init_call_barrier.act"
$R init_call_barrierQ_L_4C_5cont ($Cont C_cont, B_NoneType C_6res) {
    return $R_CONT(C_cont, B_None);
}
$R init_call_barrierQ_L_5ContD___call__($Cont $closure, $WORD $result) {
    init_call_barrierQ_L_5Cont L_self = (init_call_barrierQ_L_5Cont)$closure;
    B_NoneType G_1 = (B_NoneType)$result;
    $Cont C_cont = ($Cont)(((init_call_barrierQ_L_5Cont)(L_self))->ref0);
    return init_call_barrierQ_L_4C_5cont(C_cont, G_1);
}
$Cont init_call_barrierQ_L_5ContD___deserialize__($Cont self, $Serial$state state) {
    return $cont_restore(&init_call_barrierQ_L_5ContG_methods, self, state);
}
struct $ContClass init_call_barrierQ_L_5ContG_methods;
#line 21 "test/src/init_call_barrier.act"
$R init_call_barrierQ_L_3C_3cont ($Cont C_cont, init_call_barrierQ_Later self, B_NoneType C_4res) {
    #line 22 "test/src/init_call_barrier.act"
    return (($R (*) (init_call_barrierQ_Base, $Cont))init_call_barrierQ_BaseG_methods.__init__)(acton_wbar_object(((init_call_barrierQ_Base)self), sizeof(struct init_call_barrierQ_Base)), $SKIPRES((($Cont)((init_call_barrierQ_L_5Cont)$Cont_R1_new(&init_call_barrierQ_L_5ContG_methods, C_cont)))));
}
$R init_call_barrierQ_L_6ContD___call__($Cont $closure, $WORD $result) {
    init_call_barrierQ_L_6Cont L_self = (init_call_barrierQ_L_6Cont)$closure;
    B_NoneType G_1 = (B_NoneType)$result;
    $Cont C_cont = ($Cont)(((init_call_barrierQ_L_6Cont)(L_self))->ref0);
    init_call_barrierQ_Later self = (init_call_barrierQ_Later)(((init_call_barrierQ_L_6Cont)(L_self))->ref1);
    return init_call_barrierQ_L_3C_3cont(C_cont, self, G_1);
}
$Cont init_call_barrierQ_L_6ContD___deserialize__($Cont self, $Serial$state state) {
    return $cont_restore(&init_call_barrierQ_L_6ContG_methods, self, state);
}
struct $ContClass init_call_barrierQ_L_6ContG_methods;
B_value init_call_barrierQ_BaseD___get_attr__ (init_call_barrierQ_Base self, B_str name) {
    if (B_str_eq_lit(name, "items", sizeof("items") - 1)) {
        return (B_value)(self->items);
    }
    return B_None;
}
B_NoneType init_call_barrierQ_BaseG_init (init_call_barrierQ_Base self) {
    return B_None;
}
#line 12 "test/src/init_call_barrier.act"
$R init_call_barrierQ_BaseD___init__ (init_call_barrierQ_Base self, $Cont C_cont) {
    #line 13 "test/src/init_call_barrier.act"
    ((init_call_barrierQ_Base)(self))->items = B_list_pack_int(B_mk_list(1, toB_int(1LL)));
    return $R_CONT(C_cont, B_None);
}
void init_call_barrierQ_BaseD___serialize__ (init_call_barrierQ_Base self, $Serial$state state) {
    $step_serialize(self->items, state);
}
init_call_barrierQ_Base init_call_barrierQ_BaseD___deserialize__ (init_call_barrierQ_Base self, $Serial$state state) {
    $WORD $tmp;
    if (!self) {
        self = acton_new(sizeof(struct init_call_barrierQ_Base), &init_call_barrierQ_BaseG_methods, init_call_barrierQ_BaseG_GCKIND);
        if (!state) {
            return self;
        }
        $DREGISTER(self, state);
    }
    ACTON_STORE_ATTR(self, items, $step_deserialize(state));
    return self;
}
$R init_call_barrierQ_BaseG_new($Cont G_1) {
    init_call_barrierQ_Base $tmp = acton_new(sizeof(struct init_call_barrierQ_Base), &init_call_barrierQ_BaseG_methods, init_call_barrierQ_BaseG_GCKIND);
    init_call_barrierQ_BaseG_methods.G_init($tmp);
    return init_call_barrierQ_BaseG_methods.__init__($tmp, $CONSTCONT($tmp, G_1));
}
struct init_call_barrierQ_BaseG_class init_call_barrierQ_BaseG_methods;
B_value init_call_barrierQ_DerivedD___get_attr__ (init_call_barrierQ_Derived self, B_str name) {
    if (B_str_eq_lit(name, "items", sizeof("items") - 1)) {
        return (B_value)(self->items);
    }
    return B_None;
}
B_NoneType init_call_barrierQ_DerivedG_init (init_call_barrierQ_Derived self) {
    ((B_NoneType (*) (init_call_barrierQ_Base))init_call_barrierQ_BaseG_methods.G_init)(((init_call_barrierQ_Base)self));
    return B_None;
}
#line 16 "test/src/init_call_barrier.act"
$R init_call_barrierQ_DerivedD___init__ (init_call_barrierQ_Derived self, $Cont C_cont) {
    #line 17 "test/src/init_call_barrier.act"
    return (($R (*) (init_call_barrierQ_Base, $Cont))init_call_barrierQ_BaseG_methods.__init__)(((init_call_barrierQ_Base)self), $SKIPRES((($Cont)((init_call_barrierQ_L_2Cont)$Cont_R1_new(&init_call_barrierQ_L_2ContG_methods, C_cont)))));
}
void init_call_barrierQ_DerivedD___serialize__ (init_call_barrierQ_Derived self, $Serial$state state) {
    $step_serialize(self->items, state);
}
init_call_barrierQ_Derived init_call_barrierQ_DerivedD___deserialize__ (init_call_barrierQ_Derived self, $Serial$state state) {
    $WORD $tmp;
    if (!self) {
        self = acton_new(sizeof(struct init_call_barrierQ_Derived), &init_call_barrierQ_DerivedG_methods, init_call_barrierQ_DerivedG_GCKIND);
        if (!state) {
            return self;
        }
        $DREGISTER(self, state);
    }
    ACTON_STORE_ATTR(self, items, $step_deserialize(state));
    return self;
}
$R init_call_barrierQ_DerivedG_new($Cont G_1) {
    init_call_barrierQ_Derived $tmp = acton_new(sizeof(struct init_call_barrierQ_Derived), &init_call_barrierQ_DerivedG_methods, init_call_barrierQ_DerivedG_GCKIND);
    init_call_barrierQ_DerivedG_methods.G_init($tmp);
    return init_call_barrierQ_DerivedG_methods.__init__($tmp, $CONSTCONT($tmp, G_1));
}
struct init_call_barrierQ_DerivedG_class init_call_barrierQ_DerivedG_methods;
B_value init_call_barrierQ_LaterD___get_attr__ (init_call_barrierQ_Later self, B_str name) {
    if (B_str_eq_lit(name, "items", sizeof("items") - 1)) {
        return (B_value)(self->items);
    }
    return B_None;
}
B_NoneType init_call_barrierQ_LaterG_init (init_call_barrierQ_Later self) {
    ((B_NoneType (*) (init_call_barrierQ_Base))init_call_barrierQ_BaseG_methods.G_init)(((init_call_barrierQ_Base)self));
    return B_None;
}
#line 20 "test/src/init_call_barrier.act"
$R init_call_barrierQ_LaterD___init__ (init_call_barrierQ_Later self, $Cont C_cont) {
    #line 21 "test/src/init_call_barrier.act"
    return init_call_barrierQ_step($SKIPRES((($Cont)((init_call_barrierQ_L_6Cont)$Cont_R2_new(&init_call_barrierQ_L_6ContG_methods, C_cont, self)))));
}
void init_call_barrierQ_LaterD___serialize__ (init_call_barrierQ_Later self, $Serial$state state) {
    $step_serialize(self->items, state);
}
init_call_barrierQ_Later init_call_barrierQ_LaterD___deserialize__ (init_call_barrierQ_Later self, $Serial$state state) {
    $WORD $tmp;
    if (!self) {
        self = acton_new(sizeof(struct init_call_barrierQ_Later), &init_call_barrierQ_LaterG_methods, init_call_barrierQ_LaterG_GCKIND);
        if (!state) {
            return self;
        }
        $DREGISTER(self, state);
    }
    ACTON_STORE_ATTR(self, items, $step_deserialize(state));
    return self;
}
$R init_call_barrierQ_LaterG_new($Cont G_1) {
    init_call_barrierQ_Later $tmp = acton_new(sizeof(struct init_call_barrierQ_Later), &init_call_barrierQ_LaterG_methods, init_call_barrierQ_LaterG_GCKIND);
    init_call_barrierQ_LaterG_methods.G_init($tmp);
    return init_call_barrierQ_LaterG_methods.__init__($tmp, $CONSTCONT($tmp, G_1));
}
struct init_call_barrierQ_LaterG_class init_call_barrierQ_LaterG_methods;
B_value init_call_barrierQ_RenewD___get_attr__ (init_call_barrierQ_Renew self, B_str name) {
    if (B_str_eq_lit(name, "items", sizeof("items") - 1)) {
        return (B_value)(self->items);
    }
    return B_None;
}
B_NoneType init_call_barrierQ_RenewG_init (init_call_barrierQ_Renew self) {
    return B_None;
}
#line 27 "test/src/init_call_barrier.act"
B_NoneType init_call_barrierQ_RenewD___init__ (init_call_barrierQ_Base b) {
    #line 29 "test/src/init_call_barrier.act"
    ACTON_STORE_ATTR(((init_call_barrierQ_Base)(b)), items, B_list_pack_int(B_mk_list(1, toB_int(3LL))));
    return B_None;
}
void init_call_barrierQ_RenewD___serialize__ (init_call_barrierQ_Renew self, $Serial$state state) {
    $step_serialize(self->items, state);
}
init_call_barrierQ_Renew init_call_barrierQ_RenewD___deserialize__ (init_call_barrierQ_Renew self, $Serial$state state) {
    $WORD $tmp;
    if (!self) {
        self = acton_new(sizeof(struct init_call_barrierQ_Renew), &init_call_barrierQ_RenewG_methods, init_call_barrierQ_RenewG_GCKIND);
        if (!state) {
            return self;
        }
        $DREGISTER(self, state);
    }
    ACTON_STORE_ATTR(self, items, $step_deserialize(state));
    return self;
}
struct init_call_barrierQ_RenewG_class init_call_barrierQ_RenewG_methods;
#line 32 "test/src/init_call_barrier.act"
$R init_call_barrierQ_L_7C_7cont ($Cont C_cont, B_NoneType C_8res) {
    return $R_CONT(C_cont, B_None);
}
$R init_call_barrierQ_L_8ContD___call__($Cont $closure, $WORD $result) {
    init_call_barrierQ_L_8Cont L_self = (init_call_barrierQ_L_8Cont)$closure;
    B_NoneType G_1 = (B_NoneType)$result;
    $Cont C_cont = ($Cont)(((init_call_barrierQ_L_8Cont)(L_self))->ref0);
    return init_call_barrierQ_L_7C_7cont(C_cont, G_1);
}
$Cont init_call_barrierQ_L_8ContD___deserialize__($Cont self, $Serial$state state) {
    return $cont_restore(&init_call_barrierQ_L_8ContG_methods, self, state);
}
struct $ContClass init_call_barrierQ_L_8ContG_methods;
#line 31 "test/src/init_call_barrier.act"
$R init_call_barrierQ_reinit ($Cont C_cont, init_call_barrierQ_Base b) {
    #line 32 "test/src/init_call_barrier.act"
    return (($R (*) (init_call_barrierQ_Base, $Cont))init_call_barrierQ_BaseG_methods.__init__)(acton_wbar_object(b, sizeof(struct init_call_barrierQ_Base)), $SKIPRES((($Cont)((init_call_barrierQ_L_8Cont)$Cont_R1_new(&init_call_barrierQ_L_8ContG_methods, C_cont)))));
}
#line 34 "test/src/init_call_barrier.act"
B_NoneType init_call_barrierQ_renew (init_call_barrierQ_Base b) {
    #line 35 "test/src/init_call_barrier.act"
    ((B_NoneType (*) (init_call_barrierQ_Base))init_call_barrierQ_RenewG_methods.__init__)(b);
    return B_None;
}
int init_call_barrierQ_done$ = 0;
void init_call_barrierQ___init__ () {
    if (init_call_barrierQ_done$) return;
    init_call_barrierQ_done$ = 1;
    $cont_class_init(&init_call_barrierQ_L_2ContG_methods, "init_call_barrierQ_L_2Cont", &$Cont_R1_shape, init_call_barrierQ_L_2ContD___call__, init_call_barrierQ_L_2ContD___deserialize__);
    ACTON_GC_DESCRIBE(&init_call_barrierQ_L_2ContG_methods.methods, struct $Cont_R1, $Cont_R1G_GCFIELDS);
    $cont_class_init(&init_call_barrierQ_L_5ContG_methods, "init_call_barrierQ_L_5Cont", &$Cont_R1_shape, init_call_barrierQ_L_5ContD___call__, init_call_barrierQ_L_5ContD___deserialize__);
    ACTON_GC_DESCRIBE(&init_call_barrierQ_L_5ContG_methods.methods, struct $Cont_R1, $Cont_R1G_GCFIELDS);
    $cont_class_init(&init_call_barrierQ_L_6ContG_methods, "init_call_barrierQ_L_6Cont", &$Cont_R2_shape, init_call_barrierQ_L_6ContD___call__, init_call_barrierQ_L_6ContD___deserialize__);
    ACTON_GC_DESCRIBE(&init_call_barrierQ_L_6ContG_methods.methods, struct $Cont_R2, $Cont_R2G_GCFIELDS);
    {
        init_call_barrierQ_BaseG_methods.$name = "init_call_barrierQ_Base";
        ACTON_GC_DESCRIBE(&init_call_barrierQ_BaseG_methods, struct init_call_barrierQ_Base, init_call_barrierQ_BaseG_GCFIELDS);
        init_call_barrierQ_BaseG_methods.$superclass = ($SuperG_class)&B_objectG_methods;
        init_call_barrierQ_BaseG_methods.__get_attr__ = (B_value (*) (init_call_barrierQ_Base, B_str))init_call_barrierQ_BaseD___get_attr__;
        init_call_barrierQ_BaseG_methods.G_init = (B_NoneType (*) (init_call_barrierQ_Base))init_call_barrierQ_BaseG_init;
        init_call_barrierQ_BaseG_methods.__init__ = ($R (*) (init_call_barrierQ_Base, $Cont))init_call_barrierQ_BaseD___init__;
        init_call_barrierQ_BaseG_methods.__serialize__ = init_call_barrierQ_BaseD___serialize__;
        init_call_barrierQ_BaseG_methods.__deserialize__ = init_call_barrierQ_BaseD___deserialize__;
        $register(&init_call_barrierQ_BaseG_methods);
    }
    {
        init_call_barrierQ_DerivedG_methods.$name = "init_call_barrierQ_Derived";
        ACTON_GC_DESCRIBE(&init_call_barrierQ_DerivedG_methods, struct init_call_barrierQ_Derived, init_call_barrierQ_DerivedG_GCFIELDS);
        init_call_barrierQ_DerivedG_methods.$superclass = ($SuperG_class)&init_call_barrierQ_BaseG_methods;
        init_call_barrierQ_DerivedG_methods.__get_attr__ = (B_value (*) (init_call_barrierQ_Derived, B_str))init_call_barrierQ_DerivedD___get_attr__;
        init_call_barrierQ_DerivedG_methods.G_init = (B_NoneType (*) (init_call_barrierQ_Derived))init_call_barrierQ_DerivedG_init;
        init_call_barrierQ_DerivedG_methods.__init__ = ($R (*) (init_call_barrierQ_Derived, $Cont))init_call_barrierQ_DerivedD___init__;
        init_call_barrierQ_DerivedG_methods.__serialize__ = init_call_barrierQ_DerivedD___serialize__;
        init_call_barrierQ_DerivedG_methods.__deserialize__ = init_call_barrierQ_DerivedD___deserialize__;
        $register(&init_call_barrierQ_DerivedG_methods);
    }
    {
        init_call_barrierQ_LaterG_methods.$name = "init_call_barrierQ_Later";
        ACTON_GC_DESCRIBE(&init_call_barrierQ_LaterG_methods, struct init_call_barrierQ_Later, init_call_barrierQ_LaterG_GCFIELDS);
        init_call_barrierQ_LaterG_methods.$superclass = ($SuperG_class)&init_call_barrierQ_BaseG_methods;
        init_call_barrierQ_LaterG_methods.__get_attr__ = (B_value (*) (init_call_barrierQ_Later, B_str))init_call_barrierQ_LaterD___get_attr__;
        init_call_barrierQ_LaterG_methods.G_init = (B_NoneType (*) (init_call_barrierQ_Later))init_call_barrierQ_LaterG_init;
        init_call_barrierQ_LaterG_methods.__init__ = ($R (*) (init_call_barrierQ_Later, $Cont))init_call_barrierQ_LaterD___init__;
        init_call_barrierQ_LaterG_methods.__serialize__ = init_call_barrierQ_LaterD___serialize__;
        init_call_barrierQ_LaterG_methods.__deserialize__ = init_call_barrierQ_LaterD___deserialize__;
        $register(&init_call_barrierQ_LaterG_methods);
    }
    {
        init_call_barrierQ_RenewG_methods.$name = "init_call_barrierQ_Renew";
        ACTON_GC_DESCRIBE(&init_call_barrierQ_RenewG_methods, struct init_call_barrierQ_Renew, init_call_barrierQ_RenewG_GCFIELDS);
        init_call_barrierQ_RenewG_methods.$superclass = ($SuperG_class)&B_objectG_methods;
        init_call_barrierQ_RenewG_methods.__get_attr__ = (B_value (*) (init_call_barrierQ_Renew, B_str))init_call_barrierQ_RenewD___get_attr__;
        init_call_barrierQ_RenewG_methods.G_init = (B_NoneType (*) (init_call_barrierQ_Renew))init_call_barrierQ_RenewG_init;
        init_call_barrierQ_RenewG_methods.__init__ = (B_NoneType (*) (init_call_barrierQ_Base))init_call_barrierQ_RenewD___init__;
        init_call_barrierQ_RenewG_methods.__serialize__ = init_call_barrierQ_RenewD___serialize__;
        init_call_barrierQ_RenewG_methods.__deserialize__ = init_call_barrierQ_RenewD___deserialize__;
        $register(&init_call_barrierQ_RenewG_methods);
    }
    $cont_class_init(&init_call_barrierQ_L_8ContG_methods, "init_call_barrierQ_L_8Cont", &$Cont_R1_shape, init_call_barrierQ_L_8ContD___call__, init_call_barrierQ_L_8ContD___deserialize__);
    ACTON_GC_DESCRIBE(&init_call_barrierQ_L_8ContG_methods.methods, struct $Cont_R1, $Cont_R1G_GCFIELDS);
}