/* Acton impl hash: test-hash */
#pragma once
#include "builtin/builtin.h"
#include "rts/rts.h"
struct linesQ_Apa;
struct linesQ_Bepa;
struct linesQ_main;
typedef struct linesQ_Apa *linesQ_Apa;
typedef struct linesQ_Bepa *linesQ_Bepa;
typedef struct linesQ_main *linesQ_main;
struct linesQ_ApaG_class {
    char *$name;
    GC_word $GCdescr;
    int $class_id;
    $SuperG_class $superclass;
    B_NoneType (*__init__) (linesQ_Apa);
    void (*__serialize__) (linesQ_Apa, $Serial$state);
    linesQ_Apa (*__deserialize__) (linesQ_Apa, $Serial$state);
    B_NoneType (*__resume__) (linesQ_Apa);
    B_NoneType (*__cleanup__) (linesQ_Apa);
    B_Msg (*__startup__) (linesQ_Apa);
    $R (*__startup__G_local) (linesQ_Apa, $Cont);
    $R (*setupG_local) (linesQ_Apa, $Cont, $action);
    $R (*computeG_local) (linesQ_Apa, $Cont, $action);
    $R (*noticeG_local) (linesQ_Apa, $Cont, int64_t);
    B_Msg (*setup) (linesQ_Apa, $action);
    B_Msg (*compute) (linesQ_Apa, $action);
    B_Msg (*notice) (linesQ_Apa, int64_t);
};
struct linesQ_Apa {
    struct linesQ_ApaG_class *$class;
    B_Actor $next;
    B_Msg $msg;
    B_Msg $msg_tail;
    $Lock $msg_lock;
    $int64 $affinity;
    B_Msg $outgoing;
    B_list $newborns;
    B_Msg $waitsfor;
    $int64 $consume_hd;
    $Catcher $catcher;
    $int64 $globkey;
    int64_t apa;
    int64_t apb;
    int64_t y;
};
#define linesQ_ApaG_GCFIELDS($F, $X) \
    B_ActorG_GCFIELDS($F, $X) \
    $F(struct linesQ_Apa, apa, $X) \
    $F(struct linesQ_Apa, apb, $X) \
    $F(struct linesQ_Apa, y, $X)
#define linesQ_ApaG_GCKIND ACTON_GC_KIND(struct linesQ_Apa, linesQ_ApaG_GCFIELDS)
struct linesQ_BepaG_class {
    char *$name;
    GC_word $GCdescr;
    int $class_id;
    $SuperG_class $superclass;
    B_NoneType (*__init__) (linesQ_Bepa);
    void (*__serialize__) (linesQ_Bepa, $Serial$state);
    linesQ_Bepa (*__deserialize__) (linesQ_Bepa, $Serial$state);
    B_NoneType (*__resume__) (linesQ_Bepa);
    B_NoneType (*__cleanup__) (linesQ_Bepa);
    B_Msg (*__startup__) (linesQ_Bepa);
    $R (*__startup__G_local) (linesQ_Bepa, $Cont);
    $R (*callbackG_local) (linesQ_Bepa, $Cont, int64_t);
    B_Msg (*callback) (linesQ_Bepa, int64_t);
};
struct linesQ_Bepa {
    struct linesQ_BepaG_class *$class;
    B_Actor $next;
    B_Msg $msg;
    B_Msg $msg_tail;
    $Lock $msg_lock;
    $int64 $affinity;
    B_Msg $outgoing;
    B_list $newborns;
    B_Msg $waitsfor;
    $int64 $consume_hd;
    $Catcher $catcher;
    $int64 $globkey;
};
#define linesQ_BepaG_GCFIELDS($F, $X) \
    B_ActorG_GCFIELDS($F, $X)
#define linesQ_BepaG_GCKIND ACTON_GC_KIND(struct linesQ_Bepa, linesQ_BepaG_GCFIELDS)
struct linesQ_mainG_class {
    char *$name;
    GC_word $GCdescr;
    int $class_id;
    $SuperG_class $superclass;
    B_NoneType (*__init__) (linesQ_main, B_Env);
    void (*__serialize__) (linesQ_main, $Serial$state);
    linesQ_main (*__deserialize__) (linesQ_main, $Serial$state);
    B_NoneType (*__resume__) (linesQ_main);
    B_NoneType (*__cleanup__) (linesQ_main);
    B_Msg (*__startup__) (linesQ_main);
    $R (*__startup__G_local) (linesQ_main, $Cont);
};
struct linesQ_main {
    struct linesQ_mainG_class *$class;
    B_Actor $next;
    B_Msg $msg;
    B_Msg $msg_tail;
    $Lock $msg_lock;
    $int64 $affinity;
    B_Msg $outgoing;
    B_list $newborns;
    B_Msg $waitsfor;
    $int64 $consume_hd;
    $Catcher $catcher;
    $int64 $globkey;
    B_Env mainD_linesD_envG_capture;
};
#define linesQ_mainG_GCFIELDS($F, $X) \
    B_ActorG_GCFIELDS($F, $X) \
    $F(struct linesQ_main, mainD_linesD_envG_capture, $X)
#define linesQ_mainG_GCKIND ACTON_GC_KIND(struct linesQ_main, linesQ_mainG_GCFIELDS)
linesQ_Apa linesQ_ApaG_newact ();
linesQ_Bepa linesQ_BepaG_newact ();
linesQ_main linesQ_mainG_newact (B_Env);
extern struct linesQ_ApaG_class linesQ_ApaG_methods;
linesQ_Apa linesQ_ApaG_new();
B_NoneType linesQ_ApaD___init__(linesQ_Apa self);
$R linesQ_ApaD_setupG_local(linesQ_Apa self, $Cont C_cont, $action cb);
$R linesQ_ApaD_computeG_local(linesQ_Apa self, $Cont C_cont, $action cb);
$R linesQ_ApaD_noticeG_local(linesQ_Apa self, $Cont C_cont, int64_t i);
$R linesQ_ApaD___startup__G_local(linesQ_Apa self, $Cont C_cont);
B_Msg linesQ_ApaD_setup(linesQ_Apa self, $action cb);
B_Msg linesQ_ApaD_compute(linesQ_Apa self, $action cb);
B_Msg linesQ_ApaD_notice(linesQ_Apa self, int64_t i);
B_Msg linesQ_ApaD___startup__(linesQ_Apa self);
extern struct linesQ_BepaG_class linesQ_BepaG_methods;
linesQ_Bepa linesQ_BepaG_new();
B_NoneType linesQ_BepaD___init__(linesQ_Bepa self);
$R linesQ_BepaD_callbackG_local(linesQ_Bepa self, $Cont C_cont, int64_t i);
$R linesQ_BepaD___startup__G_local(linesQ_Bepa self, $Cont C_cont);
B_Msg linesQ_BepaD_callback(linesQ_Bepa self, int64_t i);
B_Msg linesQ_BepaD___startup__(linesQ_Bepa self);
extern struct linesQ_mainG_class linesQ_mainG_methods;
linesQ_main linesQ_mainG_new(B_Env);
B_NoneType linesQ_mainD___init__(linesQ_main self, B_Env env);
$R linesQ_mainD___startup__G_local(linesQ_main self, $Cont C_cont);
B_Msg linesQ_mainD___startup__(linesQ_main self);
void linesQ___init__ ();