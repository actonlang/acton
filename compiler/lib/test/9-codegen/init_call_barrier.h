/* Acton impl hash: test-hash */
#pragma once
#include "builtin/builtin.h"
#include "rts/rts.h"
$R init_call_barrierQ_step ($Cont);
struct init_call_barrierQ_Base;
struct init_call_barrierQ_Derived;
struct init_call_barrierQ_Later;
struct init_call_barrierQ_Renew;
typedef struct init_call_barrierQ_Base *init_call_barrierQ_Base;
typedef struct init_call_barrierQ_Derived *init_call_barrierQ_Derived;
typedef struct init_call_barrierQ_Later *init_call_barrierQ_Later;
typedef struct init_call_barrierQ_Renew *init_call_barrierQ_Renew;
struct init_call_barrierQ_BaseG_class {
    char *$name;
    GC_word $GCdescr;
    int $class_id;
    $SuperG_class $superclass;
    $R (*__init__) (init_call_barrierQ_Base, $Cont);
    void (*__serialize__) (init_call_barrierQ_Base, $Serial$state);
    init_call_barrierQ_Base (*__deserialize__) (init_call_barrierQ_Base, $Serial$state);
    B_value (*__get_attr__) (init_call_barrierQ_Base, B_str);
    B_NoneType (*G_init) (init_call_barrierQ_Base);
};
struct init_call_barrierQ_Base {
    struct init_call_barrierQ_BaseG_class *$class;
    B_list items;
};
#define init_call_barrierQ_BaseG_GCFIELDS($F, $X) \
    $F(struct init_call_barrierQ_Base, items, $X)
#define init_call_barrierQ_BaseG_GCKIND ACTON_GC_KIND(struct init_call_barrierQ_Base, init_call_barrierQ_BaseG_GCFIELDS)
struct init_call_barrierQ_DerivedG_class {
    char *$name;
    GC_word $GCdescr;
    int $class_id;
    $SuperG_class $superclass;
    $R (*__init__) (init_call_barrierQ_Derived, $Cont);
    void (*__serialize__) (init_call_barrierQ_Derived, $Serial$state);
    init_call_barrierQ_Derived (*__deserialize__) (init_call_barrierQ_Derived, $Serial$state);
    B_value (*__get_attr__) (init_call_barrierQ_Derived, B_str);
    B_NoneType (*G_init) (init_call_barrierQ_Derived);
};
struct init_call_barrierQ_Derived {
    struct init_call_barrierQ_DerivedG_class *$class;
    B_list items;
};
#define init_call_barrierQ_DerivedG_GCFIELDS($F, $X) \
    init_call_barrierQ_BaseG_GCFIELDS($F, $X)
#define init_call_barrierQ_DerivedG_GCKIND ACTON_GC_KIND(struct init_call_barrierQ_Derived, init_call_barrierQ_DerivedG_GCFIELDS)
struct init_call_barrierQ_LaterG_class {
    char *$name;
    GC_word $GCdescr;
    int $class_id;
    $SuperG_class $superclass;
    $R (*__init__) (init_call_barrierQ_Later, $Cont);
    void (*__serialize__) (init_call_barrierQ_Later, $Serial$state);
    init_call_barrierQ_Later (*__deserialize__) (init_call_barrierQ_Later, $Serial$state);
    B_value (*__get_attr__) (init_call_barrierQ_Later, B_str);
    B_NoneType (*G_init) (init_call_barrierQ_Later);
};
struct init_call_barrierQ_Later {
    struct init_call_barrierQ_LaterG_class *$class;
    B_list items;
};
#define init_call_barrierQ_LaterG_GCFIELDS($F, $X) \
    init_call_barrierQ_BaseG_GCFIELDS($F, $X)
#define init_call_barrierQ_LaterG_GCKIND ACTON_GC_KIND(struct init_call_barrierQ_Later, init_call_barrierQ_LaterG_GCFIELDS)
struct init_call_barrierQ_RenewG_class {
    char *$name;
    GC_word $GCdescr;
    int $class_id;
    $SuperG_class $superclass;
    B_NoneType (*__init__) (init_call_barrierQ_Base);
    void (*__serialize__) (init_call_barrierQ_Renew, $Serial$state);
    init_call_barrierQ_Renew (*__deserialize__) (init_call_barrierQ_Renew, $Serial$state);
    B_value (*__get_attr__) (init_call_barrierQ_Renew, B_str);
    B_NoneType (*G_init) (init_call_barrierQ_Renew);
    B_NoneType (*hook) (init_call_barrierQ_Renew);
};
struct init_call_barrierQ_Renew {
    struct init_call_barrierQ_RenewG_class *$class;
    B_NoneType items;
};
#define init_call_barrierQ_RenewG_GCFIELDS($F, $X) \
    $F(struct init_call_barrierQ_Renew, items, $X)
#define init_call_barrierQ_RenewG_GCKIND ACTON_GC_KIND(struct init_call_barrierQ_Renew, init_call_barrierQ_RenewG_GCFIELDS)
extern struct init_call_barrierQ_BaseG_class init_call_barrierQ_BaseG_methods;
$R init_call_barrierQ_BaseG_new($Cont);
B_value init_call_barrierQ_BaseD___get_attr__(init_call_barrierQ_Base self, B_str name);
B_NoneType init_call_barrierQ_BaseG_init(init_call_barrierQ_Base self);
$R init_call_barrierQ_BaseD___init__(init_call_barrierQ_Base self, $Cont C_cont);
extern struct init_call_barrierQ_DerivedG_class init_call_barrierQ_DerivedG_methods;
$R init_call_barrierQ_DerivedG_new($Cont);
B_value init_call_barrierQ_DerivedD___get_attr__(init_call_barrierQ_Derived self, B_str name);
B_NoneType init_call_barrierQ_DerivedG_init(init_call_barrierQ_Derived self);
$R init_call_barrierQ_DerivedD___init__(init_call_barrierQ_Derived self, $Cont C_cont);
extern struct init_call_barrierQ_LaterG_class init_call_barrierQ_LaterG_methods;
$R init_call_barrierQ_LaterG_new($Cont);
B_value init_call_barrierQ_LaterD___get_attr__(init_call_barrierQ_Later self, B_str name);
B_NoneType init_call_barrierQ_LaterG_init(init_call_barrierQ_Later self);
$R init_call_barrierQ_LaterD___init__(init_call_barrierQ_Later self, $Cont C_cont);
extern struct init_call_barrierQ_RenewG_class init_call_barrierQ_RenewG_methods;
B_value init_call_barrierQ_RenewD___get_attr__(init_call_barrierQ_Renew self, B_str name);
B_NoneType init_call_barrierQ_RenewG_init(init_call_barrierQ_Renew self);
B_NoneType init_call_barrierQ_RenewD___init__(init_call_barrierQ_Base b);
$R init_call_barrierQ_reinit ($Cont, init_call_barrierQ_Base);
B_NoneType init_call_barrierQ_renew (init_call_barrierQ_Base);
void init_call_barrierQ___init__ ();