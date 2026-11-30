/* Acton impl hash: test-hash */
#pragma once
#include "builtin/builtin.h"
#include "rts/rts.h"
struct deactQ_Apa;
struct deactQ_Bepa;
struct deactQ_main;
typedef struct deactQ_Apa *deactQ_Apa;
typedef struct deactQ_Bepa *deactQ_Bepa;
typedef struct deactQ_main *deactQ_main;
struct deactQ_ApaG_class {
    char *$name;
    GC_word $GCdescr;
    int $class_id;
    $SuperG_class $superclass;
    B_NoneType (*__init__) (deactQ_Apa);
    void (*__serialize__) (deactQ_Apa, $Serial$state);
    deactQ_Apa (*__deserialize__) (deactQ_Apa, $Serial$state);
    B_NoneType (*__resume__) (deactQ_Apa);
    B_NoneType (*__cleanup__) (deactQ_Apa);
    B_Msg (*__startup__) (deactQ_Apa);
    $R (*__startup__G_local) (deactQ_Apa, $Cont);
    $R (*setupG_local) (deactQ_Apa, $Cont, $action);
    $R (*computeG_local) (deactQ_Apa, $Cont, $action);
    $R (*noticeG_local) (deactQ_Apa, $Cont, int64_t);
    B_Msg (*setup) (deactQ_Apa, $action);
    B_Msg (*compute) (deactQ_Apa, $action);
    B_Msg (*notice) (deactQ_Apa, int64_t);
};
struct deactQ_Apa {
    struct deactQ_ApaG_class *$class;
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
#define deactQ_ApaG_GCFIELDS($F, $X) \
    B_ActorG_GCFIELDS($F, $X)
#define deactQ_ApaG_GCKIND ACTON_GC_KIND(struct deactQ_Apa, deactQ_ApaG_GCFIELDS)
struct deactQ_BepaG_class {
    char *$name;
    GC_word $GCdescr;
    int $class_id;
    $SuperG_class $superclass;
    B_NoneType (*__init__) (deactQ_Bepa);
    void (*__serialize__) (deactQ_Bepa, $Serial$state);
    deactQ_Bepa (*__deserialize__) (deactQ_Bepa, $Serial$state);
    B_NoneType (*__resume__) (deactQ_Bepa);
    B_NoneType (*__cleanup__) (deactQ_Bepa);
    B_Msg (*__startup__) (deactQ_Bepa);
    $R (*__startup__G_local) (deactQ_Bepa, $Cont);
    $R (*callbackG_local) (deactQ_Bepa, $Cont, int64_t);
    B_Msg (*callback) (deactQ_Bepa, int64_t);
};
struct deactQ_Bepa {
    struct deactQ_BepaG_class *$class;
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
#define deactQ_BepaG_GCFIELDS($F, $X) \
    B_ActorG_GCFIELDS($F, $X)
#define deactQ_BepaG_GCKIND ACTON_GC_KIND(struct deactQ_Bepa, deactQ_BepaG_GCFIELDS)
struct deactQ_mainG_class {
    char *$name;
    GC_word $GCdescr;
    int $class_id;
    $SuperG_class $superclass;
    B_NoneType (*__init__) (deactQ_main, B_Env);
    void (*__serialize__) (deactQ_main, $Serial$state);
    deactQ_main (*__deserialize__) (deactQ_main, $Serial$state);
    B_NoneType (*__resume__) (deactQ_main);
    B_NoneType (*__cleanup__) (deactQ_main);
    B_Msg (*__startup__) (deactQ_main);
    $R (*__startup__G_local) (deactQ_main, $Cont);
};
struct deactQ_main {
    struct deactQ_mainG_class *$class;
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
    B_Env mainD_deactD_envG_capture;
};
#define deactQ_mainG_GCFIELDS($F, $X) \
    B_ActorG_GCFIELDS($F, $X) \
    $F(struct deactQ_main, mainD_deactD_envG_capture, $X)
#define deactQ_mainG_GCKIND ACTON_GC_KIND(struct deactQ_main, deactQ_mainG_GCFIELDS)
deactQ_Apa deactQ_ApaG_newact ();
deactQ_Bepa deactQ_BepaG_newact ();
deactQ_main deactQ_mainG_newact (B_Env);
extern struct deactQ_ApaG_class deactQ_ApaG_methods;
deactQ_Apa deactQ_ApaG_new();
B_NoneType deactQ_ApaD___init__(deactQ_Apa self);
$R deactQ_ApaD_setupG_local(deactQ_Apa self, $Cont C_cont, $action cb);
$R deactQ_ApaD_computeG_local(deactQ_Apa self, $Cont C_cont, $action cb);
$R deactQ_ApaD_noticeG_local(deactQ_Apa self, $Cont C_cont, int64_t i);
$R deactQ_ApaD___startup__G_local(deactQ_Apa self, $Cont C_cont);
B_Msg deactQ_ApaD_setup(deactQ_Apa self, $action cb);
B_Msg deactQ_ApaD_compute(deactQ_Apa self, $action cb);
B_Msg deactQ_ApaD_notice(deactQ_Apa self, int64_t i);
B_Msg deactQ_ApaD___startup__(deactQ_Apa self);
extern struct deactQ_BepaG_class deactQ_BepaG_methods;
deactQ_Bepa deactQ_BepaG_new();
B_NoneType deactQ_BepaD___init__(deactQ_Bepa self);
$R deactQ_BepaD_callbackG_local(deactQ_Bepa self, $Cont C_cont, int64_t i);
$R deactQ_BepaD___startup__G_local(deactQ_Bepa self, $Cont C_cont);
B_Msg deactQ_BepaD_callback(deactQ_Bepa self, int64_t i);
B_Msg deactQ_BepaD___startup__(deactQ_Bepa self);
extern struct deactQ_mainG_class deactQ_mainG_methods;
deactQ_main deactQ_mainG_new(B_Env);
B_NoneType deactQ_mainD___init__(deactQ_main self, B_Env env);
$R deactQ_mainD___startup__G_local(deactQ_main self, $Cont C_cont);
B_Msg deactQ_mainD___startup__(deactQ_main self);
void deactQ___init__ ();