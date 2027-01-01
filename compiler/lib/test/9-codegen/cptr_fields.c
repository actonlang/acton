/* Acton impl hash: test-hash */
#include "rts/common.h"
#include "out/types/cptr_fields.h"
static const struct B_str cptr_fieldsQ_str$0 = {&B_strG_methods, 15, 15, (unsigned char *)"after the store"};
struct cptr_fieldsQ_L_1proc;
struct cptr_fieldsQ_L_2proc;
typedef struct cptr_fieldsQ_L_1proc *cptr_fieldsQ_L_1proc;
typedef struct cptr_fieldsQ_L_2proc *cptr_fieldsQ_L_2proc;
typedef struct $Proc0_R1 *cptr_fieldsQ_L_3proc;
struct cptr_fieldsQ_L_1procG_class {
    char *$name;
    GC_word $GCdescr;
    int $class_id;
    $SuperG_class $superclass;
    B_NoneType (*__init__) (cptr_fieldsQ_L_1proc, cptr_fieldsQ_Conn, $WORD);
    void (*__serialize__) (cptr_fieldsQ_L_1proc, $Serial$state);
    cptr_fieldsQ_L_1proc (*__deserialize__) (cptr_fieldsQ_L_1proc, $Serial$state);
    $R (*__call__) (cptr_fieldsQ_L_1proc, $Cont);
};
struct cptr_fieldsQ_L_1proc {
    struct cptr_fieldsQ_L_1procG_class *$class;
    cptr_fieldsQ_Conn self;
    $WORD h;
};
#define cptr_fieldsQ_L_1procG_GCFIELDS($F, $X) \
    $F(struct cptr_fieldsQ_L_1proc, self, $X) \
    $F(struct cptr_fieldsQ_L_1proc, h, $X)
#define cptr_fieldsQ_L_1procG_GCKIND ACTON_GC_KIND(struct cptr_fieldsQ_L_1proc, cptr_fieldsQ_L_1procG_GCFIELDS)
struct cptr_fieldsQ_L_2procG_class {
    char *$name;
    GC_word $GCdescr;
    int $class_id;
    $SuperG_class $superclass;
    B_NoneType (*__init__) (cptr_fieldsQ_L_2proc, cptr_fieldsQ_Conn, $WORD);
    void (*__serialize__) (cptr_fieldsQ_L_2proc, $Serial$state);
    cptr_fieldsQ_L_2proc (*__deserialize__) (cptr_fieldsQ_L_2proc, $Serial$state);
    $R (*__call__) (cptr_fieldsQ_L_2proc, $Cont);
};
struct cptr_fieldsQ_L_2proc {
    struct cptr_fieldsQ_L_2procG_class *$class;
    cptr_fieldsQ_Conn self;
    $WORD h;
};
#define cptr_fieldsQ_L_2procG_GCFIELDS($F, $X) \
    $F(struct cptr_fieldsQ_L_2proc, self, $X) \
    $F(struct cptr_fieldsQ_L_2proc, h, $X)
#define cptr_fieldsQ_L_2procG_GCKIND ACTON_GC_KIND(struct cptr_fieldsQ_L_2proc, cptr_fieldsQ_L_2procG_GCFIELDS)
extern struct cptr_fieldsQ_L_1procG_class cptr_fieldsQ_L_1procG_methods;
cptr_fieldsQ_L_1proc cptr_fieldsQ_L_1procG_new(cptr_fieldsQ_Conn, $WORD);
$R cptr_fieldsQ_L_1procD___call__(cptr_fieldsQ_L_1proc L_self, $Cont C_cont);
extern struct cptr_fieldsQ_L_2procG_class cptr_fieldsQ_L_2procG_methods;
cptr_fieldsQ_L_2proc cptr_fieldsQ_L_2procG_new(cptr_fieldsQ_Conn, $WORD);
$R cptr_fieldsQ_L_2procD___call__(cptr_fieldsQ_L_2proc L_self, $Cont C_cont);
extern struct $Proc0Class cptr_fieldsQ_L_3procG_methods;
$R cptr_fieldsQ_L_3procD___call__($proc $closure, $Cont $continuation);
$proc cptr_fieldsQ_L_3procD___deserialize__($proc self, $Serial$state state);
extern B_ShowD_cptr cptr_fieldsQ_W_88module;
extern B_ShowD_list cptr_fieldsQ_W_89module;
#include "test/src/cptr_fields.ext.c"
ACTON_GC_CHECK_FIELDS(struct cptr_fieldsQ_Handle, cptr_fieldsQ_HandleG_GCFIELDS, 1);
ACTON_GC_CHECK_FIELDS(struct cptr_fieldsQ_L_1proc, cptr_fieldsQ_L_1procG_GCFIELDS, 1);
ACTON_GC_CHECK_FIELDS(struct cptr_fieldsQ_L_2proc, cptr_fieldsQ_L_2procG_GCFIELDS, 1);
ACTON_GC_CHECK_FIELDS(struct cptr_fieldsQ_Conn, cptr_fieldsQ_ConnG_GCFIELDS, 1);
ACTON_GC_CHECK_PARENT(struct cptr_fieldsQ_Conn, B_ActorG_GCFIELDS, _h);
B_ShowD_cptr cptr_fieldsQ_W_88module;
B_ShowD_list cptr_fieldsQ_W_89module;
B_value cptr_fieldsQ_HandleD___get_attr__ (cptr_fieldsQ_Handle self, B_str name) {
    if (B_str_eq_lit(name, "p", sizeof("p") - 1)) {
        return (B_value)toB_cptr(self->p);
    }
    if (B_str_eq_lit(name, "opt", sizeof("opt") - 1)) {
        return (B_value)toB_cptr(self->opt);
    }
    if (B_str_eq_lit(name, "count", sizeof("count") - 1)) {
        return (B_value)cptr_fieldsQ_HandleG_optional_box_count(self);
    }
    return B_None;
}
B_NoneType cptr_fieldsQ_HandleG_init (cptr_fieldsQ_Handle self) {
    return B_None;
}
#line 12 "test/src/cptr_fields.act"
B_NoneType cptr_fieldsQ_HandleD___init__ (cptr_fieldsQ_Handle self, $WORD p) {
    #line 13 "test/src/cptr_fields.act"
    ((cptr_fieldsQ_Handle)(self))->p = p;
    #line 14 "test/src/cptr_fields.act"
    ((cptr_fieldsQ_Handle)(self))->opt = NULL;
    #line 15 "test/src/cptr_fields.act"
    cptr_fieldsQ_HandleG_optional_set_count(((cptr_fieldsQ_Handle)(self)), B_optional_int_none());
    return B_None;
}
#line 17 "test/src/cptr_fields.act"
B_NoneType cptr_fieldsQ_HandleD_set (cptr_fieldsQ_Handle self, $WORD p, $WORD q) {
    #line 18 "test/src/cptr_fields.act"
    ACTON_STORE_ATTR(((cptr_fieldsQ_Handle)(self)), p, p);
    #line 19 "test/src/cptr_fields.act"
    ACTON_STORE_ATTR(((cptr_fieldsQ_Handle)(self)), opt, q);
    return B_None;
}
#line 21 "test/src/cptr_fields.act"
B_NoneType cptr_fieldsQ_HandleD_clear (cptr_fieldsQ_Handle self) {
    #line 22 "test/src/cptr_fields.act"
    ((cptr_fieldsQ_Handle)(self))->opt = NULL;
    return B_None;
}
void cptr_fieldsQ_HandleD___serialize__ (cptr_fieldsQ_Handle self, $Serial$state state) {
    $val_serialize(CPTR_ID, &self->p, state);
    $val_serialize(CPTR_ID, &self->opt, state);
    $step_serialize(cptr_fieldsQ_HandleG_optional_box_count(self), state);
}
cptr_fieldsQ_Handle cptr_fieldsQ_HandleD___deserialize__ (cptr_fieldsQ_Handle self, $Serial$state state) {
    $WORD $tmp;
    if (!self) {
        self = acton_new(sizeof(struct cptr_fieldsQ_Handle), &cptr_fieldsQ_HandleG_methods, cptr_fieldsQ_HandleG_GCKIND);
        cptr_fieldsQ_HandleG_optional_init(self);
        if (!state) {
            return self;
        }
        $DREGISTER(self, state);
    }
    $val_deserialize(state);
    self->p = NULL;
    $val_deserialize(state);
    self->opt = NULL;
    cptr_fieldsQ_HandleG_optional_set_count(self, B_optional_int_from_box($step_deserialize(state)));
    return self;
}
cptr_fieldsQ_Handle cptr_fieldsQ_HandleG_new($WORD G_1) {
    cptr_fieldsQ_Handle $tmp = acton_new(sizeof(struct cptr_fieldsQ_Handle), &cptr_fieldsQ_HandleG_methods, cptr_fieldsQ_HandleG_GCKIND);
    cptr_fieldsQ_HandleG_optional_init($tmp);
    cptr_fieldsQ_HandleG_methods.G_init($tmp);
    cptr_fieldsQ_HandleG_methods.__init__($tmp, G_1);
    return $tmp;
}
struct cptr_fieldsQ_HandleG_class cptr_fieldsQ_HandleG_methods;
$WORD cptr_fieldsQ__open ();
/*
#line 24 "test/src/cptr_fields.act"
$WORD cptr_fieldsQ__open () {
    #line 25 "test/src/cptr_fields.act"
    // NotImplemented
}
*/
$WORD cptr_fieldsQ__maybe (bool give);
/*
#line 27 "test/src/cptr_fields.act"
$WORD cptr_fieldsQ__maybe (bool give) {
    #line 28 "test/src/cptr_fields.act"
    // NotImplemented
}
*/
int64_t cptr_fieldsQ__size ($WORD p);
/*
#line 30 "test/src/cptr_fields.act"
int64_t cptr_fieldsQ__size ($WORD p) {
    #line 31 "test/src/cptr_fields.act"
    // NotImplemented
}
*/
#line 33 "test/src/cptr_fields.act"
B_list cptr_fieldsQ_handles ($WORD p, $WORD q) {
    #line 34 "test/src/cptr_fields.act"
    B_list N_tmp = B_mk_list(3, toB_cptr(p) , toB_cptr(q) , B_None);
    #line 34 "test/src/cptr_fields.act"
    return N_tmp;
}
#line 36 "test/src/cptr_fields.act"
$WORD cptr_fieldsQ_first (B_list xs) {
    #line 37 "test/src/cptr_fields.act"
    $WORD N_1tmp = B_list_base_getitem(((B_list_base)xs), 0LL);
    #line 37 "test/src/cptr_fields.act"
    return N_1tmp;
}
#line 39 "test/src/cptr_fields.act"
int64_t cptr_fieldsQ_size_of (B_list xs) {
    #line 40 "test/src/cptr_fields.act"
    $WORD q = fromB_cptr(((B_cptr (*) (B_list))cptr_fieldsQ_first)(xs));
    #line 41 "test/src/cptr_fields.act"
    if ($ISNOTNONE0(q)) {
        #line 42 "test/src/cptr_fields.act"
        int64_t N_2tmp = cptr_fieldsQ__size(q);
        #line 42 "test/src/cptr_fields.act"
        return N_2tmp;
    }
    #line 43 "test/src/cptr_fields.act"
    int64_t N_3tmp = -1LL;
    #line 43 "test/src/cptr_fields.act"
    return N_3tmp;
}
#line 45 "test/src/cptr_fields.act"
bool cptr_fieldsQ_same ($WORD p, $WORD q) {
    #line 46 "test/src/cptr_fields.act"
    bool V_same_12 = (q == p);
    #line 46 "test/src/cptr_fields.act"
    bool V_same_13 = ((V_same_12) ? ((B_bool)((B_bool)toB_bool(V_same_12)))->val : (q == NULL));
    #line 46 "test/src/cptr_fields.act"
    bool N_4tmp = V_same_13;
    #line 46 "test/src/cptr_fields.act"
    return N_4tmp;
}
#line 48 "test/src/cptr_fields.act"
B_str cptr_fieldsQ_describe (B_list ps, $WORD q) {
    B_Show W_describe_17 = (B_Show)B_ShowD_cptrG_witness;
    B_Show W_describe_4 = ((B_Show)cptr_fieldsQ_W_89module);
    #line 49 "test/src/cptr_fields.act"
    B_str N_5tmp = B_str_add(B_strG_new(W_describe_4, ps), B_strG_new(W_describe_17, toB_cptr(q)));
    #line 49 "test/src/cptr_fields.act"
    return N_5tmp;
}
#line 51 "test/src/cptr_fields.act"
int64_t cptr_fieldsQ_nones (B_list xs) {
    struct B_IteratorD_list N_6iterG_iterator_storage;
    #line 52 "test/src/cptr_fields.act"
    int64_t n = 0LL;
    #line 53 "test/src/cptr_fields.act"
    B_Iterator N_6iter = B_list_base_iter_init(&N_6iterG_iterator_storage, xs);
    #line 53 "test/src/cptr_fields.act"
    while (true) {
        $MaybeWord N_7maybe;
        B_Iterator N_7maybeG_next_iter = N_6iter;
        N_7maybe.just = B_IteratorD_listD_next((B_IteratorD_list)N_7maybeG_next_iter, &N_7maybe.val);
        $WORD x;
        if (N_7maybe.just) {
            x = fromB_cptr(N_7maybe.val);
            #line 54 "test/src/cptr_fields.act"
            if ($ISNONE0(x)) {
                #line 55 "test/src/cptr_fields.act"
                n += 1LL;
            }
        }
        else {
            break;
        }
    }
    #line 56 "test/src/cptr_fields.act"
    return n;
}
#line 58 "test/src/cptr_fields.act"
$WORD cptr_fieldsQ_kept ($WORD p) {
    #line 59 "test/src/cptr_fields.act"
    volatile $WORD q = NULL;
    #line 60 "test/src/cptr_fields.act"
    B_BaseException N_10x;
    {
        struct JumpBuf $frame;
        if ($PUSH(&$frame)) {
            #line 61 "test/src/cptr_fields.act"
            q = p;
            #line 62 "test/src/cptr_fields.act"
            $RAISE(((B_BaseException)$exceptionShow((B_Show)((B_Show)((B_Show)B_ShowD_ExceptionG_new())), (B_BaseException)B_ValueErrorG_new(((B_str)&cptr_fieldsQ_str$0)))));
            __builtin_unreachable();
            $DROP();
        }
        else {
            N_10x = $POP();
            if ($ISINSTANCE0(N_10x, B_ValueError)) {
                #line 64 "test/src/cptr_fields.act"
            }
            else {
                $RAISE(N_10x);
                __builtin_unreachable();
            }
        }
    }
    #line 65 "test/src/cptr_fields.act"
    return q;
}
#line 67 "test/src/cptr_fields.act"
bool cptr_fieldsQ_truth ($WORD p) {
    #line 68 "test/src/cptr_fields.act"
    bool N_11tmp = B_valueD___bool__(((B_value)toB_cptr(p)));
    #line 68 "test/src/cptr_fields.act"
    return N_11tmp;
}
$R cptr_fieldsQ_L_1procD___call__ (cptr_fieldsQ_L_1proc L_self, $Cont C_cont) {
    cptr_fieldsQ_Conn self = ((cptr_fieldsQ_L_1proc)(L_self))->self;
    $WORD h = (($WORD)((cptr_fieldsQ_L_1proc)(L_self))->h);
    return (($R (*) ($WORD, $Cont, $WORD))((cptr_fieldsQ_Conn)(self))->$class->_on_openG_local)(self, C_cont, h);
}
static const struct $ClosureField cptr_fieldsQ_L_1procD_fields[] = {
    {offsetof(struct cptr_fieldsQ_L_1proc, self), sizeof(((cptr_fieldsQ_L_1proc)0)->self), $CLOSURE_REF},
    {offsetof(struct cptr_fieldsQ_L_1proc, h), sizeof(((cptr_fieldsQ_L_1proc)0)->h), CPTR_ID},
};
static const struct $ClosureLayout cptr_fieldsQ_L_1procD_layout = {
    sizeof(struct cptr_fieldsQ_L_1proc), ($SerializableG_class)&cptr_fieldsQ_L_1procG_methods, cptr_fieldsQ_L_1procG_GCKIND, 2, cptr_fieldsQ_L_1procD_fields
};
void cptr_fieldsQ_L_1procD___serialize__(cptr_fieldsQ_L_1proc self, $Serial$state state) {
    $closure_serialize(self, &cptr_fieldsQ_L_1procD_layout, state);
}
cptr_fieldsQ_L_1proc cptr_fieldsQ_L_1procD___deserialize__(cptr_fieldsQ_L_1proc self, $Serial$state state) {
    return $closure_deserialize(self, &cptr_fieldsQ_L_1procD_layout, state);
}
cptr_fieldsQ_L_1proc cptr_fieldsQ_L_1procG_new(cptr_fieldsQ_Conn G_1, $WORD G_2) {
    cptr_fieldsQ_L_1proc $tmp = acton_new(sizeof(struct cptr_fieldsQ_L_1proc), &cptr_fieldsQ_L_1procG_methods, cptr_fieldsQ_L_1procG_GCKIND);
    $tmp->self = G_1;
    $tmp->h = G_2;
    return $tmp;
}
struct cptr_fieldsQ_L_1procG_class cptr_fieldsQ_L_1procG_methods;
$R cptr_fieldsQ_L_2procD___call__ (cptr_fieldsQ_L_2proc L_self, $Cont C_cont) {
    cptr_fieldsQ_Conn self = ((cptr_fieldsQ_L_2proc)(L_self))->self;
    $WORD h = (($WORD)((cptr_fieldsQ_L_2proc)(L_self))->h);
    return (($R (*) ($WORD, $Cont, $WORD))((cptr_fieldsQ_Conn)(self))->$class->_on_closeG_local)(self, C_cont, h);
}
_Static_assert($CLOSURE_FIELD_EQ(cptr_fieldsQ_L_2proc, self, cptr_fieldsQ_L_1proc, self) && $CLOSURE_FIELD_EQ(cptr_fieldsQ_L_2proc, h, cptr_fieldsQ_L_1proc, h), "Closure capture layout mismatch");
static const struct $ClosureLayout cptr_fieldsQ_L_2procD_layout = {
    sizeof(struct cptr_fieldsQ_L_2proc), ($SerializableG_class)&cptr_fieldsQ_L_2procG_methods, cptr_fieldsQ_L_2procG_GCKIND, 2, cptr_fieldsQ_L_1procD_fields
};
void cptr_fieldsQ_L_2procD___serialize__(cptr_fieldsQ_L_2proc self, $Serial$state state) {
    $closure_serialize(self, &cptr_fieldsQ_L_2procD_layout, state);
}
cptr_fieldsQ_L_2proc cptr_fieldsQ_L_2procD___deserialize__(cptr_fieldsQ_L_2proc self, $Serial$state state) {
    return $closure_deserialize(self, &cptr_fieldsQ_L_2procD_layout, state);
}
cptr_fieldsQ_L_2proc cptr_fieldsQ_L_2procG_new(cptr_fieldsQ_Conn G_1, $WORD G_2) {
    cptr_fieldsQ_L_2proc $tmp = acton_new(sizeof(struct cptr_fieldsQ_L_2proc), &cptr_fieldsQ_L_2procG_methods, cptr_fieldsQ_L_2procG_GCKIND);
    $tmp->self = G_1;
    $tmp->h = G_2;
    return $tmp;
}
struct cptr_fieldsQ_L_2procG_class cptr_fieldsQ_L_2procG_methods;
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
#line 70 "test/src/cptr_fields.act"
B_NoneType cptr_fieldsQ_ConnD___init__ (cptr_fieldsQ_Conn self) {
    ((B_NoneType (*) (B_Actor))B_ActorG_methods.__init__)(acton_wbar_object(((B_Actor)self), sizeof(struct B_Actor)));
    ((B_Actor)self);
    #line 71 "test/src/cptr_fields.act"
    ((cptr_fieldsQ_Conn)(self))->_h = NULL;
    return B_None;
}
#line 73 "test/src/cptr_fields.act"
$R cptr_fieldsQ_ConnD__on_openG_local (cptr_fieldsQ_Conn self, $Cont C_cont, $WORD h) {
    #line 74 "test/src/cptr_fields.act"
    ACTON_STORE_ATTR(((cptr_fieldsQ_Conn)(self)), _h, h);
    return $R_CONT(C_cont, B_None);
}
#line 76 "test/src/cptr_fields.act"
$R cptr_fieldsQ_ConnD__on_closeG_local (cptr_fieldsQ_Conn self, $Cont C_cont, $WORD h) {
    #line 77 "test/src/cptr_fields.act"
    if (h == (($WORD)((cptr_fieldsQ_Conn)(self))->_h)) {
        #line 78 "test/src/cptr_fields.act"
        ((cptr_fieldsQ_Conn)(self))->_h = NULL;
    }
    return $R_CONT(C_cont, B_None);
}
#line 80 "test/src/cptr_fields.act"
$R cptr_fieldsQ_ConnD_closedG_local (cptr_fieldsQ_Conn self, $Cont C_cont) {
    #line 81 "test/src/cptr_fields.act"
    bool N_12tmp = $ISNONE0((($WORD)((cptr_fieldsQ_Conn)(self))->_h));
    #line 81 "test/src/cptr_fields.act"
    return $R_CONT(C_cont, toB_bool(N_12tmp));
}
#line 73 "test/src/cptr_fields.act"
B_Msg cptr_fieldsQ_ConnD__on_open (cptr_fieldsQ_Conn self, $WORD h) {
    return $ASYNC(((B_Actor)self), (($Cont)cptr_fieldsQ_L_1procG_new(self, h)));
}
#line 76 "test/src/cptr_fields.act"
B_Msg cptr_fieldsQ_ConnD__on_close (cptr_fieldsQ_Conn self, $WORD h) {
    return $ASYNC(((B_Actor)self), (($Cont)cptr_fieldsQ_L_2procG_new(self, h)));
}
#line 80 "test/src/cptr_fields.act"
B_Msg cptr_fieldsQ_ConnD_closed (cptr_fieldsQ_Conn self) {
    return ((B_Msg)$ASYNC(((B_Actor)self), (($Cont)((cptr_fieldsQ_L_3proc)$Proc0_R1_new(&cptr_fieldsQ_L_3procG_methods, self)))));
}
void cptr_fieldsQ_ConnD___serialize__ (cptr_fieldsQ_Conn self, $Serial$state state) {
    B_ActorG_methods.__serialize__((B_Actor)self, state);
    $val_serialize(CPTR_ID, &self->_h, state);
}
cptr_fieldsQ_Conn cptr_fieldsQ_ConnD___deserialize__ (cptr_fieldsQ_Conn self, $Serial$state state) {
    $WORD $tmp;
    if (!self) {
        self = acton_new(sizeof(struct cptr_fieldsQ_Conn), &cptr_fieldsQ_ConnG_methods, cptr_fieldsQ_ConnG_GCKIND);
        if (!state) {
            return self;
        }
        $DREGISTER(self, state);
    }
    B_ActorG_methods.__deserialize__((B_Actor)self, state);
    $val_deserialize(state);
    self->_h = NULL;
    return self;
}
void cptr_fieldsQ_ConnD_GCfinalizer (void *obj, void *cdata) {
    cptr_fieldsQ_Conn self = (cptr_fieldsQ_Conn)obj;
    self->$class->__cleanup__(self);
}
cptr_fieldsQ_Conn cptr_fieldsQ_ConnG_new() {
    cptr_fieldsQ_Conn $tmp = acton_new(sizeof(struct cptr_fieldsQ_Conn), &cptr_fieldsQ_ConnG_methods, cptr_fieldsQ_ConnG_GCKIND);
    cptr_fieldsQ_ConnG_methods.__init__($tmp);
    return $tmp;
}
struct cptr_fieldsQ_ConnG_class cptr_fieldsQ_ConnG_methods;
#line 70 "test/src/cptr_fields.act"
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
    cptr_fieldsQ_W_88module = (B_ShowD_cptr)B_ShowD_cptrG_witness;
    cptr_fieldsQ_W_89module = B_ShowD_listG_new(((B_Show)cptr_fieldsQ_W_88module));
}
int cptr_fieldsQ_done$ = 0;
void cptr_fieldsQ___init__ () {
    if (cptr_fieldsQ_done$) return;
    cptr_fieldsQ_done$ = 1;
    cptr_fieldsQ___ext_init__ ();
    {
        cptr_fieldsQ_HandleG_methods.$name = "cptr_fieldsQ_Handle";
        ACTON_GC_DESCRIBE(&cptr_fieldsQ_HandleG_methods, struct cptr_fieldsQ_Handle, cptr_fieldsQ_HandleG_GCFIELDS);
        cptr_fieldsQ_HandleG_methods.$superclass = ($SuperG_class)&B_objectG_methods;
        cptr_fieldsQ_HandleG_methods.__get_attr__ = (B_value (*) (cptr_fieldsQ_Handle, B_str))cptr_fieldsQ_HandleD___get_attr__;
        cptr_fieldsQ_HandleG_methods.G_init = (B_NoneType (*) (cptr_fieldsQ_Handle))cptr_fieldsQ_HandleG_init;
        cptr_fieldsQ_HandleG_methods.__init__ = (B_NoneType (*) (cptr_fieldsQ_Handle, $WORD))cptr_fieldsQ_HandleD___init__;
        cptr_fieldsQ_HandleG_methods.set = (B_NoneType (*) (cptr_fieldsQ_Handle, $WORD, $WORD))cptr_fieldsQ_HandleD_set;
        cptr_fieldsQ_HandleG_methods.clear = (B_NoneType (*) (cptr_fieldsQ_Handle))cptr_fieldsQ_HandleD_clear;
        cptr_fieldsQ_HandleG_methods.__serialize__ = cptr_fieldsQ_HandleD___serialize__;
        cptr_fieldsQ_HandleG_methods.__deserialize__ = cptr_fieldsQ_HandleD___deserialize__;
        $register(&cptr_fieldsQ_HandleG_methods);
    }
    {
        cptr_fieldsQ_L_1procG_methods.$name = "cptr_fieldsQ_L_1proc";
        ACTON_GC_DESCRIBE(&cptr_fieldsQ_L_1procG_methods, struct cptr_fieldsQ_L_1proc, cptr_fieldsQ_L_1procG_GCFIELDS);
        cptr_fieldsQ_L_1procG_methods.$superclass = ($SuperG_class)&$procG_methods;
        cptr_fieldsQ_L_1procG_methods.__init__ = NULL;
        cptr_fieldsQ_L_1procG_methods.__call__ = ($R (*) (cptr_fieldsQ_L_1proc, $Cont))cptr_fieldsQ_L_1procD___call__;
        cptr_fieldsQ_L_1procG_methods.__serialize__ = cptr_fieldsQ_L_1procD___serialize__;
        cptr_fieldsQ_L_1procG_methods.__deserialize__ = cptr_fieldsQ_L_1procD___deserialize__;
        $register(&cptr_fieldsQ_L_1procG_methods);
    }
    {
        cptr_fieldsQ_L_2procG_methods.$name = "cptr_fieldsQ_L_2proc";
        ACTON_GC_DESCRIBE(&cptr_fieldsQ_L_2procG_methods, struct cptr_fieldsQ_L_2proc, cptr_fieldsQ_L_2procG_GCFIELDS);
        cptr_fieldsQ_L_2procG_methods.$superclass = ($SuperG_class)&$procG_methods;
        cptr_fieldsQ_L_2procG_methods.__init__ = NULL;
        cptr_fieldsQ_L_2procG_methods.__call__ = ($R (*) (cptr_fieldsQ_L_2proc, $Cont))cptr_fieldsQ_L_2procD___call__;
        cptr_fieldsQ_L_2procG_methods.__serialize__ = cptr_fieldsQ_L_2procD___serialize__;
        cptr_fieldsQ_L_2procG_methods.__deserialize__ = cptr_fieldsQ_L_2procD___deserialize__;
        $register(&cptr_fieldsQ_L_2procG_methods);
    }
    $proc0_class_init(&cptr_fieldsQ_L_3procG_methods, "cptr_fieldsQ_L_3proc", &$Proc0_R1_shape, cptr_fieldsQ_L_3procD___call__, cptr_fieldsQ_L_3procD___deserialize__);
    ACTON_GC_DESCRIBE(&cptr_fieldsQ_L_3procG_methods.methods, struct $Proc0_R1, $Proc0_R1G_GCFIELDS);
    {
        cptr_fieldsQ_ConnG_methods.$name = "cptr_fieldsQ_Conn";
        ACTON_GC_DESCRIBE(&cptr_fieldsQ_ConnG_methods, struct cptr_fieldsQ_Conn, cptr_fieldsQ_ConnG_GCFIELDS);
        cptr_fieldsQ_ConnG_methods.$superclass = ($SuperG_class)&B_ActorG_methods;
        cptr_fieldsQ_ConnG_methods.__resume__ = (B_NoneType (*) (cptr_fieldsQ_Conn))B_ActorG_methods.__resume__;
        cptr_fieldsQ_ConnG_methods.__cleanup__ = (B_NoneType (*) (cptr_fieldsQ_Conn))B_ActorG_methods.__cleanup__;
        cptr_fieldsQ_ConnG_methods.__startup__ = (B_Msg (*) (cptr_fieldsQ_Conn))B_ActorG_methods.__startup__;
        cptr_fieldsQ_ConnG_methods.__startup__G_local = ($R (*) (cptr_fieldsQ_Conn, $Cont))B_ActorG_methods.__startup__G_local;
        cptr_fieldsQ_ConnG_methods.__init__ = (B_NoneType (*) (cptr_fieldsQ_Conn))cptr_fieldsQ_ConnD___init__;
        cptr_fieldsQ_ConnG_methods._on_openG_local = ($R (*) (cptr_fieldsQ_Conn, $Cont, $WORD))cptr_fieldsQ_ConnD__on_openG_local;
        cptr_fieldsQ_ConnG_methods._on_closeG_local = ($R (*) (cptr_fieldsQ_Conn, $Cont, $WORD))cptr_fieldsQ_ConnD__on_closeG_local;
        cptr_fieldsQ_ConnG_methods.closedG_local = ($R (*) (cptr_fieldsQ_Conn, $Cont))cptr_fieldsQ_ConnD_closedG_local;
        cptr_fieldsQ_ConnG_methods._on_open = (B_Msg (*) (cptr_fieldsQ_Conn, $WORD))cptr_fieldsQ_ConnD__on_open;
        cptr_fieldsQ_ConnG_methods._on_close = (B_Msg (*) (cptr_fieldsQ_Conn, $WORD))cptr_fieldsQ_ConnD__on_close;
        cptr_fieldsQ_ConnG_methods.closed = (B_Msg (*) (cptr_fieldsQ_Conn))cptr_fieldsQ_ConnD_closed;
        cptr_fieldsQ_ConnG_methods.__serialize__ = cptr_fieldsQ_ConnD___serialize__;
        cptr_fieldsQ_ConnG_methods.__deserialize__ = cptr_fieldsQ_ConnD___deserialize__;
        $register(&cptr_fieldsQ_ConnG_methods);
    }
    cptr_fieldsQ___init__$g0();
}