/* Acton impl hash: test-hash */
#include "rts/common.h"
#include "out/types/cptr_fields.h"
struct cptr_fieldsQ_L_1proc;
typedef struct cptr_fieldsQ_L_1proc *cptr_fieldsQ_L_1proc;
typedef struct $Proc0_R2 *cptr_fieldsQ_L_2proc;
typedef struct $Proc0_R1 *cptr_fieldsQ_L_3proc;
struct cptr_fieldsQ_L_1procG_class {
    char *$GCINFO;
    int $class_id;
    $SuperG_class $superclass;
    B_NoneType (*__init__) (cptr_fieldsQ_L_1proc, cptr_fieldsQ_Conn, uint64_t);
    void (*__serialize__) (cptr_fieldsQ_L_1proc, $Serial$state);
    cptr_fieldsQ_L_1proc (*__deserialize__) (cptr_fieldsQ_L_1proc, $Serial$state);
    $R (*__call__) (cptr_fieldsQ_L_1proc, $Cont);
};
struct cptr_fieldsQ_L_1proc {
    struct cptr_fieldsQ_L_1procG_class *$class;
    cptr_fieldsQ_Conn self;
    uint64_t h;
};
extern struct cptr_fieldsQ_L_1procG_class cptr_fieldsQ_L_1procG_methods;
cptr_fieldsQ_L_1proc cptr_fieldsQ_L_1procG_new(cptr_fieldsQ_Conn, uint64_t);
$R cptr_fieldsQ_L_1procD___call__(cptr_fieldsQ_L_1proc L_self, $Cont C_cont);
extern struct $Proc0Class cptr_fieldsQ_L_2procG_methods;
$R cptr_fieldsQ_L_2procD___call__($proc $closure, $Cont $continuation);
$proc cptr_fieldsQ_L_2procD___deserialize__($proc self, $Serial$state state);
extern struct $Proc0Class cptr_fieldsQ_L_3procG_methods;
$R cptr_fieldsQ_L_3procD___call__($proc $closure, $Cont $continuation);
$proc cptr_fieldsQ_L_3procD___deserialize__($proc self, $Serial$state state);
extern B_ShowD_u64 cptr_fieldsQ_W_84module;
extern B_ShowD_list cptr_fieldsQ_W_85module;
extern B_OrdD_u64 cptr_fieldsQ_W_65module;
extern $EqOpt cptr_fieldsQ_W_66module;
#include "test/src/cptr_fields.ext.c"
B_ShowD_u64 cptr_fieldsQ_W_84module;
B_ShowD_list cptr_fieldsQ_W_85module;
B_OrdD_u64 cptr_fieldsQ_W_65module;
$EqOpt cptr_fieldsQ_W_66module;
B_value cptr_fieldsQ_HandleD___get_attr__ (cptr_fieldsQ_Handle self, B_str name) {
    if (name->nbytes == sizeof("p") - 1 && memcmp(name->str, "p", sizeof("p") - 1) == 0) {
        return (B_value)toB_u64(self->p);
    }
    if (name->nbytes == sizeof("opt") - 1 && memcmp(name->str, "opt", sizeof("opt") - 1) == 0) {
        return (B_value)cptr_fieldsQ_HandleG_optional_box_opt(self);
    }
    if (name->nbytes == sizeof("count") - 1 && memcmp(name->str, "count", sizeof("count") - 1) == 0) {
        return (B_value)cptr_fieldsQ_HandleG_optional_box_count(self);
    }
    return B_None;
}
B_NoneType cptr_fieldsQ_HandleG_init (cptr_fieldsQ_Handle self) {
    return B_None;
}
#line 10 "test/src/cptr_fields.act"
B_NoneType cptr_fieldsQ_HandleD___init__ (cptr_fieldsQ_Handle self, uint64_t p) {
    #line 11 "test/src/cptr_fields.act"
    ((cptr_fieldsQ_Handle)(self))->p = p;
    #line 12 "test/src/cptr_fields.act"
    cptr_fieldsQ_HandleG_optional_set_opt(((cptr_fieldsQ_Handle)(self)), B_optional_u64_none());
    #line 13 "test/src/cptr_fields.act"
    cptr_fieldsQ_HandleG_optional_set_count(((cptr_fieldsQ_Handle)(self)), B_optional_int_none());
    return B_None;
}
#line 15 "test/src/cptr_fields.act"
B_NoneType cptr_fieldsQ_HandleD_set (cptr_fieldsQ_Handle self, uint64_t p, B_u64 q) {
    ((cptr_fieldsQ_Handle)(self))->p = p;
    cptr_fieldsQ_HandleG_optional_set_opt(((cptr_fieldsQ_Handle)(self)), B_optional_u64_from_box(q));
    return B_None;
}
#line 19 "test/src/cptr_fields.act"
B_NoneType cptr_fieldsQ_HandleD_clear (cptr_fieldsQ_Handle self) {
    cptr_fieldsQ_HandleG_optional_set_opt(((cptr_fieldsQ_Handle)(self)), B_optional_u64_none());
    return B_None;
}
void cptr_fieldsQ_HandleD___serialize__ (cptr_fieldsQ_Handle self, $Serial$state state) {
    $val_serialize(U64_ID, &self->p, state);
    $step_serialize(cptr_fieldsQ_HandleG_optional_box_opt(self), state);
    $step_serialize(cptr_fieldsQ_HandleG_optional_box_count(self), state);
}
cptr_fieldsQ_Handle cptr_fieldsQ_HandleD___deserialize__ (cptr_fieldsQ_Handle self, $Serial$state state) {
    $WORD $tmp;
    if (!self) {
        if (!state) {
            self = acton_malloc(sizeof(struct cptr_fieldsQ_Handle));
            self->$class = &cptr_fieldsQ_HandleG_methods;
            cptr_fieldsQ_HandleG_optional_init(self);
            return self;
        }
        self = $DNEW(cptr_fieldsQ_Handle, state);
    }
    $tmp = $val_deserialize(state);
    memcpy(&self->p, &$tmp, sizeof(self->p));
    cptr_fieldsQ_HandleG_optional_set_opt(self, B_optional_u64_from_box($step_deserialize(state)));
    cptr_fieldsQ_HandleG_optional_set_count(self, B_optional_int_from_box($step_deserialize(state)));
    return self;
}
cptr_fieldsQ_Handle cptr_fieldsQ_HandleG_new(uint64_t G_1) {
    cptr_fieldsQ_Handle $tmp = acton_malloc(sizeof(struct cptr_fieldsQ_Handle));
    $tmp->$class = &cptr_fieldsQ_HandleG_methods;
    cptr_fieldsQ_HandleG_optional_init($tmp);
    cptr_fieldsQ_HandleG_methods.G_init($tmp);
    cptr_fieldsQ_HandleG_methods.__init__($tmp, G_1);
    return $tmp;
}
struct cptr_fieldsQ_HandleG_class cptr_fieldsQ_HandleG_methods;
uint64_t cptr_fieldsQ__open ();
/*
#line 22 "test/src/cptr_fields.act"
uint64_t cptr_fieldsQ__open () {
    #line 23 "test/src/cptr_fields.act"
    // NotImplemented
}
*/
B_u64 cptr_fieldsQ__maybe (bool give);
/*
#line 25 "test/src/cptr_fields.act"
B_u64 cptr_fieldsQ__maybe (bool give) {
    #line 26 "test/src/cptr_fields.act"
    // NotImplemented
}
*/
int64_t cptr_fieldsQ__size (uint64_t p);
/*
#line 28 "test/src/cptr_fields.act"
int64_t cptr_fieldsQ__size (uint64_t p) {
    #line 29 "test/src/cptr_fields.act"
    // NotImplemented
}
*/
#line 31 "test/src/cptr_fields.act"
B_list cptr_fieldsQ_handles (uint64_t p, B_u64 q) {
    B_list N_tmp = B_mk_list(3, toB_u64(p) , q , B_None);
    #line 32 "test/src/cptr_fields.act"
    return N_tmp;
}
#line 34 "test/src/cptr_fields.act"
$WORD cptr_fieldsQ_first (B_list xs) {
    $WORD N_1tmp = B_list_base_getitem(((B_list_base)xs), 0LL);
    #line 35 "test/src/cptr_fields.act"
    return N_1tmp;
}
#line 37 "test/src/cptr_fields.act"
int64_t cptr_fieldsQ_size_of (B_list xs) {
    #line 38 "test/src/cptr_fields.act"
    B_OptionalU64 q = B_optional_u64_from_box(((B_u64 (*) (B_list))cptr_fieldsQ_first)(xs));
    #line 39 "test/src/cptr_fields.act"
    if ((q).present) {
        int64_t N_2tmp = cptr_fieldsQ__size(((uint64_t)((q).value)));
        #line 40 "test/src/cptr_fields.act"
        return N_2tmp;
    }
    int64_t N_3tmp = -1LL;
    #line 41 "test/src/cptr_fields.act"
    return N_3tmp;
}
#line 43 "test/src/cptr_fields.act"
bool cptr_fieldsQ_same (uint64_t p, B_u64 q) {
    B_Eq W_same_16 = (B_Eq)B_OrdD_u64G_witness;
    B_Eq W_same_5 = ((B_Eq)cptr_fieldsQ_W_66module);
    bool V_same_12 = ((bool (*) ($WORD, B_u64, B_u64))((B_Eq)(W_same_5))->$class->__eq__)(W_same_5, q, toB_u64(p));
    bool V_same_13 = ((V_same_12) ? ((B_bool)((B_bool)toB_bool(V_same_12)))->val : !(B_optional_u64_from_box(q)).present);
    bool N_4tmp = V_same_13;
    #line 44 "test/src/cptr_fields.act"
    return N_4tmp;
}
#line 46 "test/src/cptr_fields.act"
B_str cptr_fieldsQ_describe (B_list ps, B_u64 q) {
    B_Show W_describe_17 = (B_Show)B_ShowD_u64G_witness;
    B_Show W_describe_4 = ((B_Show)cptr_fieldsQ_W_85module);
    B_str N_5tmp = B_str_add(B_strG_new(W_describe_4, ps), ({ $WORD $show_value = q; $show_value ? B_u64_str((B_u64)$show_value) : B_None_str; }));
    #line 47 "test/src/cptr_fields.act"
    return N_5tmp;
}
#line 49 "test/src/cptr_fields.act"
int64_t cptr_fieldsQ_nones (B_list xs) {
    struct B_IteratorD_list N_6iterG_iterator_storage;
    #line 50 "test/src/cptr_fields.act"
    int64_t n = 0LL;
    B_Iterator N_6iter = B_list_base_iter_init(&N_6iterG_iterator_storage, xs);
    #line 51 "test/src/cptr_fields.act"
    while (true) {
        $MaybeWord N_7maybe;
        B_Iterator N_7maybeG_next_iter = N_6iter;
        N_7maybe.just = N_7maybeG_next_iter->$class->__next__(N_7maybeG_next_iter, &N_7maybe.val);
        B_u64 x;
        if (N_7maybe.just) {
            x = N_7maybe.val;
            #line 52 "test/src/cptr_fields.act"
            if (!(B_optional_u64_from_box(x)).present) {
                n += 1LL;
            }
        }
        else {
            break;
        }
    }
    #line 54 "test/src/cptr_fields.act"
    return n;
}
#line 56 "test/src/cptr_fields.act"
B_u64 cptr_fieldsQ_kept (uint64_t p) {
    #line 57 "test/src/cptr_fields.act"
    volatile B_OptionalU64 q = B_optional_u64_none();
    B_BaseException N_10x;
    {
        struct JumpBuf $frame;
        if ($PUSH(&$frame)) {
            #line 59 "test/src/cptr_fields.act"
            q = B_optional_u64_some(p);
            #line 60 "test/src/cptr_fields.act"
            $RAISE(((B_BaseException)$exceptionShow((B_Show)((B_Show)((B_Show)B_ShowD_ExceptionG_new())), (B_BaseException)B_ValueErrorG_new(actStrFromLiteral("after the store", 15, 15)))));
            __builtin_unreachable();
            $DROP();
        }
        else {
            N_10x = $POP();
            if ($ISINSTANCE0(N_10x, B_ValueError)) {
                #line 62 "test/src/cptr_fields.act"
            }
            else {
                $RAISE(N_10x);
                __builtin_unreachable();
            }
        }
    }
    #line 63 "test/src/cptr_fields.act"
    return B_optional_u64_box(q);
}
#line 65 "test/src/cptr_fields.act"
bool cptr_fieldsQ_truth (uint64_t p) {
    bool N_11tmp = p != 0UL;
    #line 66 "test/src/cptr_fields.act"
    return N_11tmp;
}
$R cptr_fieldsQ_L_1procD___call__ (cptr_fieldsQ_L_1proc L_self, $Cont C_cont) {
    cptr_fieldsQ_Conn self = ((cptr_fieldsQ_L_1proc)(L_self))->self;
    uint64_t h = ((uint64_t)((cptr_fieldsQ_L_1proc)(L_self))->h);
    return (($R (*) ($WORD, $Cont, uint64_t))((cptr_fieldsQ_Conn)(self))->$class->_on_openG_local)(self, C_cont, h);
}
static const struct $ClosureField cptr_fieldsQ_L_1procD_fields[] = {
    {offsetof(struct cptr_fieldsQ_L_1proc, self), sizeof(((cptr_fieldsQ_L_1proc)0)->self), $CLOSURE_REF},
    {offsetof(struct cptr_fieldsQ_L_1proc, h), sizeof(((cptr_fieldsQ_L_1proc)0)->h), U64_ID},
};
static const struct $ClosureLayout cptr_fieldsQ_L_1procD_layout = {
    sizeof(struct cptr_fieldsQ_L_1proc), ($SerializableG_class)&cptr_fieldsQ_L_1procG_methods, 2, cptr_fieldsQ_L_1procD_fields
};
void cptr_fieldsQ_L_1procD___serialize__(cptr_fieldsQ_L_1proc self, $Serial$state state) {
    $closure_serialize(self, &cptr_fieldsQ_L_1procD_layout, state);
}
cptr_fieldsQ_L_1proc cptr_fieldsQ_L_1procD___deserialize__(cptr_fieldsQ_L_1proc self, $Serial$state state) {
    return $closure_deserialize(self, &cptr_fieldsQ_L_1procD_layout, state);
}
cptr_fieldsQ_L_1proc cptr_fieldsQ_L_1procG_new(cptr_fieldsQ_Conn G_1, uint64_t G_2) {
    cptr_fieldsQ_L_1proc $tmp = acton_malloc(sizeof(struct cptr_fieldsQ_L_1proc));
    $tmp->$class = &cptr_fieldsQ_L_1procG_methods;
    $tmp->self = G_1;
    $tmp->h = G_2;
    return $tmp;
}
struct cptr_fieldsQ_L_1procG_class cptr_fieldsQ_L_1procG_methods;
$R cptr_fieldsQ_L_2procD___call__($proc $closure, $Cont $continuation) {
    cptr_fieldsQ_L_2proc L_self = (cptr_fieldsQ_L_2proc)$closure;
    $Cont C_cont = ($Cont)$continuation;
    cptr_fieldsQ_Conn self = (cptr_fieldsQ_Conn)(((cptr_fieldsQ_L_2proc)(L_self))->ref0);
    B_u64 h = B_optional_box_field((B_u64)(((cptr_fieldsQ_L_2proc)(L_self))->ref1));
    return (($R (*) ($WORD, $Cont, B_u64))((cptr_fieldsQ_Conn)(self))->$class->_on_closeG_local)(self, C_cont, h);
}
$proc cptr_fieldsQ_L_2procD___deserialize__($proc self, $Serial$state state) {
    return $proc0_restore(&cptr_fieldsQ_L_2procG_methods, self, state);
}
struct $Proc0Class cptr_fieldsQ_L_2procG_methods;
$R cptr_fieldsQ_L_3procD___call__($proc $closure, $Cont $continuation) {
    cptr_fieldsQ_L_3proc L_self = (cptr_fieldsQ_L_3proc)$closure;
    $Cont C_cont = ($Cont)$continuation;
    cptr_fieldsQ_Conn self = (cptr_fieldsQ_Conn)(((cptr_fieldsQ_L_3proc)(L_self))->ref0);
    return (($R (*) ($WORD, $Cont))((cptr_fieldsQ_Conn)(self))->$class->closedG_local)(self, C_cont);
}
$proc cptr_fieldsQ_L_3procD___deserialize__($proc self, $Serial$state state) {
    return $proc0_restore(&cptr_fieldsQ_L_3procG_methods, self, state);
}
struct $Proc0Class cptr_fieldsQ_L_3procG_methods;
B_NoneType cptr_fieldsQ_ConnD___init__ (cptr_fieldsQ_Conn self) {
    ((B_NoneType (*) (B_Actor))B_ActorG_methods.__init__)(acton_wbar_object(((B_Actor)self), sizeof(struct B_Actor)));
    ((B_Actor)self);
    #line 69 "test/src/cptr_fields.act"
    cptr_fieldsQ_ConnG_optional_set__h(((cptr_fieldsQ_Conn)(self)), B_optional_u64_none());
    return B_None;
}
#line 71 "test/src/cptr_fields.act"
$R cptr_fieldsQ_ConnD__on_openG_local (cptr_fieldsQ_Conn self, $Cont C_cont, uint64_t h) {
    #line 72 "test/src/cptr_fields.act"
    cptr_fieldsQ_ConnG_optional_set__h(((cptr_fieldsQ_Conn)(self)), B_optional_u64_some(h));
    return $R_CONT(C_cont, B_None);
}
#line 74 "test/src/cptr_fields.act"
$R cptr_fieldsQ_ConnD__on_closeG_local (cptr_fieldsQ_Conn self, $Cont C_cont, B_u64 h) {
    B_Eq W_Conn_23 = (B_Eq)B_OrdD_u64G_witness;
    B_Eq W_Conn_18 = ((B_Eq)cptr_fieldsQ_W_66module);
    #line 75 "test/src/cptr_fields.act"
    if (((bool (*) ($WORD, B_u64, B_u64))((B_Eq)(W_Conn_18))->$class->__eq__)(W_Conn_18, h, cptr_fieldsQ_ConnG_optional_box__h(((cptr_fieldsQ_Conn)(self))))) {
        #line 76 "test/src/cptr_fields.act"
        cptr_fieldsQ_ConnG_optional_set__h(((cptr_fieldsQ_Conn)(self)), B_optional_u64_none());
    }
    return $R_CONT(C_cont, B_None);
}
#line 78 "test/src/cptr_fields.act"
$R cptr_fieldsQ_ConnD_closedG_local (cptr_fieldsQ_Conn self, $Cont C_cont) {
    bool N_12tmp = !(B_optional_u64_load(cptr_fieldsQ_ConnG_optional_get__h(((cptr_fieldsQ_Conn)(self))))).present;
    return $R_CONT(C_cont, toB_bool(N_12tmp));
}
B_Msg cptr_fieldsQ_ConnD__on_open (cptr_fieldsQ_Conn self, uint64_t h) {
    return $ASYNC(((B_Actor)self), (($Cont)cptr_fieldsQ_L_1procG_new(self, h)));
}
B_Msg cptr_fieldsQ_ConnD__on_close (cptr_fieldsQ_Conn self, B_u64 h) {
    return $ASYNC(((B_Actor)self), (($Cont)((cptr_fieldsQ_L_2proc)$Proc0_R2_new(&cptr_fieldsQ_L_2procG_methods, self, h))));
}
B_Msg cptr_fieldsQ_ConnD_closed (cptr_fieldsQ_Conn self) {
    return ((B_Msg)$ASYNC(((B_Actor)self), (($Cont)((cptr_fieldsQ_L_3proc)$Proc0_R1_new(&cptr_fieldsQ_L_3procG_methods, self)))));
}
void cptr_fieldsQ_ConnD___serialize__ (cptr_fieldsQ_Conn self, $Serial$state state) {
    B_ActorG_methods.__serialize__((B_Actor)self, state);
    $step_serialize(cptr_fieldsQ_ConnG_optional_box__h(self), state);
}
cptr_fieldsQ_Conn cptr_fieldsQ_ConnD___deserialize__ (cptr_fieldsQ_Conn self, $Serial$state state) {
    $WORD $tmp;
    if (!self) {
        if (!state) {
            self = acton_malloc(sizeof(struct cptr_fieldsQ_Conn));
            self->$class = &cptr_fieldsQ_ConnG_methods;
            cptr_fieldsQ_ConnG_optional_init(self);
            return self;
        }
        self = $DNEW(cptr_fieldsQ_Conn, state);
    }
    B_ActorG_methods.__deserialize__((B_Actor)self, state);
    cptr_fieldsQ_ConnG_optional_set__h(self, B_optional_u64_from_box($step_deserialize(state)));
    return self;
}
void cptr_fieldsQ_ConnD_GCfinalizer (void *obj, void *cdata) {
    cptr_fieldsQ_Conn self = (cptr_fieldsQ_Conn)obj;
    self->$class->__cleanup__(self);
}
cptr_fieldsQ_Conn cptr_fieldsQ_ConnG_new() {
    cptr_fieldsQ_Conn $tmp = acton_malloc(sizeof(struct cptr_fieldsQ_Conn));
    $tmp->$class = &cptr_fieldsQ_ConnG_methods;
    cptr_fieldsQ_ConnG_optional_init($tmp);
    cptr_fieldsQ_ConnG_methods.__init__($tmp);
    return $tmp;
}
struct cptr_fieldsQ_ConnG_class cptr_fieldsQ_ConnG_methods;
cptr_fieldsQ_Conn cptr_fieldsQ_ConnG_newact () {
    B_Actor N_construction_parent = $ConstructionBegin();
    cptr_fieldsQ_Conn G_act;
    {
        struct JumpBuf $frame;
        if ($PUSH(&$frame)) {
            G_act = $NEWACTOR(cptr_fieldsQ_Conn);
            $ConstructionEnter(((B_Actor)G_act));
            if ((void*)G_act->$class->__cleanup__ != (void*)B_ActorD___cleanup__) $InstallFinalizer(G_act, cptr_fieldsQ_ConnD_GCfinalizer);
            ((B_NoneType (*) ($WORD))((cptr_fieldsQ_Conn)(G_act))->$class->__init__)(G_act);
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
static void cptr_fieldsQ___init__$g0 () {
    cptr_fieldsQ_W_84module = (B_ShowD_u64)B_ShowD_u64G_witness;
    cptr_fieldsQ_W_85module = B_ShowD_listG_new(((B_Show)cptr_fieldsQ_W_84module));
    cptr_fieldsQ_W_65module = (B_OrdD_u64)B_OrdD_u64G_witness;
    cptr_fieldsQ_W_66module = $EqOptG_new(((B_Eq)cptr_fieldsQ_W_65module));
}
int cptr_fieldsQ_done$ = 0;
void cptr_fieldsQ___init__ () {
    if (cptr_fieldsQ_done$) return;
    cptr_fieldsQ_done$ = 1;
    cptr_fieldsQ___ext_init__ ();
    {
        cptr_fieldsQ_HandleG_methods.$GCINFO = "cptr_fieldsQ_Handle";
        cptr_fieldsQ_HandleG_methods.$superclass = ($SuperG_class)&B_objectG_methods;
        cptr_fieldsQ_HandleG_methods.__get_attr__ = (B_value (*) (cptr_fieldsQ_Handle, B_str))cptr_fieldsQ_HandleD___get_attr__;
        cptr_fieldsQ_HandleG_methods.G_init = (B_NoneType (*) (cptr_fieldsQ_Handle))cptr_fieldsQ_HandleG_init;
        cptr_fieldsQ_HandleG_methods.__init__ = (B_NoneType (*) (cptr_fieldsQ_Handle, uint64_t))cptr_fieldsQ_HandleD___init__;
        cptr_fieldsQ_HandleG_methods.set = (B_NoneType (*) (cptr_fieldsQ_Handle, uint64_t, B_u64))cptr_fieldsQ_HandleD_set;
        cptr_fieldsQ_HandleG_methods.clear = (B_NoneType (*) (cptr_fieldsQ_Handle))cptr_fieldsQ_HandleD_clear;
        cptr_fieldsQ_HandleG_methods.__serialize__ = cptr_fieldsQ_HandleD___serialize__;
        cptr_fieldsQ_HandleG_methods.__deserialize__ = cptr_fieldsQ_HandleD___deserialize__;
        $register(&cptr_fieldsQ_HandleG_methods);
    }
    {
        cptr_fieldsQ_L_1procG_methods.$GCINFO = "cptr_fieldsQ_L_1proc";
        cptr_fieldsQ_L_1procG_methods.$superclass = ($SuperG_class)&$procG_methods;
        cptr_fieldsQ_L_1procG_methods.__init__ = NULL;
        cptr_fieldsQ_L_1procG_methods.__call__ = ($R (*) (cptr_fieldsQ_L_1proc, $Cont))cptr_fieldsQ_L_1procD___call__;
        cptr_fieldsQ_L_1procG_methods.__serialize__ = cptr_fieldsQ_L_1procD___serialize__;
        cptr_fieldsQ_L_1procG_methods.__deserialize__ = cptr_fieldsQ_L_1procD___deserialize__;
        $register(&cptr_fieldsQ_L_1procG_methods);
    }
    $proc0_class_init(&cptr_fieldsQ_L_2procG_methods, "cptr_fieldsQ_L_2proc", &$Proc0_R2_shape, cptr_fieldsQ_L_2procD___call__, cptr_fieldsQ_L_2procD___deserialize__);
    $proc0_class_init(&cptr_fieldsQ_L_3procG_methods, "cptr_fieldsQ_L_3proc", &$Proc0_R1_shape, cptr_fieldsQ_L_3procD___call__, cptr_fieldsQ_L_3procD___deserialize__);
    {
        cptr_fieldsQ_ConnG_methods.$GCINFO = "cptr_fieldsQ_Conn";
        cptr_fieldsQ_ConnG_methods.$superclass = ($SuperG_class)&B_ActorG_methods;
        cptr_fieldsQ_ConnG_methods.__resume__ = (B_NoneType (*) (cptr_fieldsQ_Conn))B_ActorG_methods.__resume__;
        cptr_fieldsQ_ConnG_methods.__cleanup__ = (B_NoneType (*) (cptr_fieldsQ_Conn))B_ActorG_methods.__cleanup__;
        cptr_fieldsQ_ConnG_methods.__startup__ = (B_Msg (*) (cptr_fieldsQ_Conn))B_ActorG_methods.__startup__;
        cptr_fieldsQ_ConnG_methods.__startup__G_local = ($R (*) (cptr_fieldsQ_Conn, $Cont))B_ActorG_methods.__startup__G_local;
        cptr_fieldsQ_ConnG_methods.__init__ = (B_NoneType (*) (cptr_fieldsQ_Conn))cptr_fieldsQ_ConnD___init__;
        cptr_fieldsQ_ConnG_methods._on_openG_local = ($R (*) (cptr_fieldsQ_Conn, $Cont, uint64_t))cptr_fieldsQ_ConnD__on_openG_local;
        cptr_fieldsQ_ConnG_methods._on_closeG_local = ($R (*) (cptr_fieldsQ_Conn, $Cont, B_u64))cptr_fieldsQ_ConnD__on_closeG_local;
        cptr_fieldsQ_ConnG_methods.closedG_local = ($R (*) (cptr_fieldsQ_Conn, $Cont))cptr_fieldsQ_ConnD_closedG_local;
        cptr_fieldsQ_ConnG_methods._on_open = (B_Msg (*) (cptr_fieldsQ_Conn, uint64_t))cptr_fieldsQ_ConnD__on_open;
        cptr_fieldsQ_ConnG_methods._on_close = (B_Msg (*) (cptr_fieldsQ_Conn, B_u64))cptr_fieldsQ_ConnD__on_close;
        cptr_fieldsQ_ConnG_methods.closed = (B_Msg (*) (cptr_fieldsQ_Conn))cptr_fieldsQ_ConnD_closed;
        cptr_fieldsQ_ConnG_methods.__serialize__ = cptr_fieldsQ_ConnD___serialize__;
        cptr_fieldsQ_ConnG_methods.__deserialize__ = cptr_fieldsQ_ConnD___deserialize__;
        $register(&cptr_fieldsQ_ConnG_methods);
    }
    cptr_fieldsQ___init__$g0();
}