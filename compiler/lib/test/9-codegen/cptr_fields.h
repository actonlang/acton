/* Acton impl hash: test-hash */
#pragma once
#include "builtin/builtin.h"
#include "rts/rts.h"
struct cptr_fieldsQ_Handle;
typedef struct cptr_fieldsQ_Handle *cptr_fieldsQ_Handle;
struct cptr_fieldsQ_HandleG_class {
    char *$name;
    GC_word $GCdescr;
    int $class_id;
    $SuperG_class $superclass;
    B_NoneType (*__init__) (cptr_fieldsQ_Handle, $WORD);
    void (*__serialize__) (cptr_fieldsQ_Handle, $Serial$state);
    cptr_fieldsQ_Handle (*__deserialize__) (cptr_fieldsQ_Handle, $Serial$state);
    B_value (*__get_attr__) (cptr_fieldsQ_Handle, B_str);
    B_NoneType (*G_init) (cptr_fieldsQ_Handle);
    B_NoneType (*set) (cptr_fieldsQ_Handle, $WORD, $WORD);
    B_NoneType (*clear) (cptr_fieldsQ_Handle);
};
#define cptr_fieldsQ_HandleG_optional_layout_count uint64_t $optional_cptr_fieldsQ_Handle_0; int64_t count;
#define cptr_fieldsQ_HandleG_optional_get_count($receiver) ({ cptr_fieldsQ_Handle $opt_obj = ($receiver); B_optional_int_load_packed(&$opt_obj->count, &$opt_obj->$optional_cptr_fieldsQ_Handle_0, (UINT64_C(1) << 0)); })
#define cptr_fieldsQ_HandleG_optional_box_count($receiver) B_optional_int_box(cptr_fieldsQ_HandleG_optional_get_count($receiver))
#define cptr_fieldsQ_HandleG_optional_set_count($receiver, $input) do { __auto_type $opt_value = ($input); cptr_fieldsQ_Handle $opt_obj = ($receiver); B_optional_int_store_packed(&$opt_obj->count, &$opt_obj->$optional_cptr_fieldsQ_Handle_0, (UINT64_C(1) << 0), $opt_value); } while (0)
#define cptr_fieldsQ_HandleG_optional_init_count($receiver) ((cptr_fieldsQ_Handle)($receiver))->$optional_cptr_fieldsQ_Handle_0 = 0
#define cptr_fieldsQ_HandleG_optional_init($receiver) do { cptr_fieldsQ_HandleG_optional_init_count($receiver); } while (0)
struct cptr_fieldsQ_Handle {
    struct cptr_fieldsQ_HandleG_class *$class;
    $WORD p;
    $WORD opt;
    uint64_t $optional_cptr_fieldsQ_Handle_0;
    int64_t count;
};
#define cptr_fieldsQ_HandleG_GCFIELDS($F, $X) \
    $F(struct cptr_fieldsQ_Handle, p, $X) \
    $F(struct cptr_fieldsQ_Handle, opt, $X) \
    $F(struct cptr_fieldsQ_Handle, $optional_cptr_fieldsQ_Handle_0, $X) \
    $F(struct cptr_fieldsQ_Handle, count, $X)
#define cptr_fieldsQ_HandleG_GCKIND ACTON_GC_KIND(struct cptr_fieldsQ_Handle, cptr_fieldsQ_HandleG_GCFIELDS)
extern struct cptr_fieldsQ_HandleG_class cptr_fieldsQ_HandleG_methods;
cptr_fieldsQ_Handle cptr_fieldsQ_HandleG_new($WORD);
B_value cptr_fieldsQ_HandleD___get_attr__(cptr_fieldsQ_Handle self, B_str name);
B_NoneType cptr_fieldsQ_HandleG_init(cptr_fieldsQ_Handle self);
B_NoneType cptr_fieldsQ_HandleD___init__(cptr_fieldsQ_Handle self, $WORD p);
B_NoneType cptr_fieldsQ_HandleD_set(cptr_fieldsQ_Handle self, $WORD p, $WORD q);
B_NoneType cptr_fieldsQ_HandleD_clear(cptr_fieldsQ_Handle self);
$WORD cptr_fieldsQ__open ();
$WORD cptr_fieldsQ__maybe (bool);
int64_t cptr_fieldsQ__size ($WORD);
B_list cptr_fieldsQ_handles ($WORD, $WORD);
$WORD cptr_fieldsQ_first (B_list);
int64_t cptr_fieldsQ_size_of (B_list);
bool cptr_fieldsQ_same ($WORD, $WORD);
B_str cptr_fieldsQ_describe (B_list, $WORD);
int64_t cptr_fieldsQ_nones (B_list);
$WORD cptr_fieldsQ_kept ($WORD);
bool cptr_fieldsQ_truth ($WORD);
struct cptr_fieldsQ_Conn;
typedef struct cptr_fieldsQ_Conn *cptr_fieldsQ_Conn;
struct cptr_fieldsQ_ConnG_class {
    char *$name;
    GC_word $GCdescr;
    int $class_id;
    $SuperG_class $superclass;
    B_NoneType (*__init__) (cptr_fieldsQ_Conn);
    void (*__serialize__) (cptr_fieldsQ_Conn, $Serial$state);
    cptr_fieldsQ_Conn (*__deserialize__) (cptr_fieldsQ_Conn, $Serial$state);
    B_NoneType (*__resume__) (cptr_fieldsQ_Conn);
    B_NoneType (*__cleanup__) (cptr_fieldsQ_Conn);
    B_Msg (*__startup__) (cptr_fieldsQ_Conn);
    $R (*__startup__G_local) (cptr_fieldsQ_Conn, $Cont);
    $R (*_on_openG_local) (cptr_fieldsQ_Conn, $Cont, $WORD);
    $R (*_on_closeG_local) (cptr_fieldsQ_Conn, $Cont, $WORD);
    $R (*closedG_local) (cptr_fieldsQ_Conn, $Cont);
    B_Msg (*_on_open) (cptr_fieldsQ_Conn, $WORD);
    B_Msg (*_on_close) (cptr_fieldsQ_Conn, $WORD);
    B_Msg (*closed) (cptr_fieldsQ_Conn);
};
struct cptr_fieldsQ_Conn {
    struct cptr_fieldsQ_ConnG_class *$class;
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
    $WORD _h;
};
#define cptr_fieldsQ_ConnG_GCFIELDS($F, $X) \
    B_ActorG_GCFIELDS($F, $X) \
    $F(struct cptr_fieldsQ_Conn, _h, $X)
#define cptr_fieldsQ_ConnG_GCKIND ACTON_GC_KIND(struct cptr_fieldsQ_Conn, cptr_fieldsQ_ConnG_GCFIELDS)
cptr_fieldsQ_Conn cptr_fieldsQ_ConnG_newact ();
extern struct cptr_fieldsQ_ConnG_class cptr_fieldsQ_ConnG_methods;
cptr_fieldsQ_Conn cptr_fieldsQ_ConnG_new();
B_NoneType cptr_fieldsQ_ConnD___init__(cptr_fieldsQ_Conn self);
$R cptr_fieldsQ_ConnD__on_openG_local(cptr_fieldsQ_Conn self, $Cont C_cont, $WORD h);
$R cptr_fieldsQ_ConnD__on_closeG_local(cptr_fieldsQ_Conn self, $Cont C_cont, $WORD h);
$R cptr_fieldsQ_ConnD_closedG_local(cptr_fieldsQ_Conn self, $Cont C_cont);
B_Msg cptr_fieldsQ_ConnD__on_open(cptr_fieldsQ_Conn self, $WORD h);
B_Msg cptr_fieldsQ_ConnD__on_close(cptr_fieldsQ_Conn self, $WORD h);
B_Msg cptr_fieldsQ_ConnD_closed(cptr_fieldsQ_Conn self);
void cptr_fieldsQ___init__ ();