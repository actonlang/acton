/* Acton impl hash: test-hash */
#pragma once
#include "builtin/builtin.h"
#include "rts/rts.h"
struct gc_field_listsQ_Scalars;
struct gc_field_listsQ_Fixed;
struct gc_field_listsQ_Optionals;
struct gc_field_listsQ_Point;
struct gc_field_listsQ_Holder;
struct gc_field_listsQ_IntHolder;
struct gc_field_listsQ_OptHolder;
struct gc_field_listsQ_Pair;
struct gc_field_listsQ_Flags;
struct gc_field_listsQ_Wide;
struct gc_field_listsQ_SubOptionals;
struct gc_field_listsQ_Fault;
struct gc_field_listsQ_Native;
typedef struct gc_field_listsQ_Scalars *gc_field_listsQ_Scalars;
typedef struct gc_field_listsQ_Fixed *gc_field_listsQ_Fixed;
typedef struct gc_field_listsQ_Optionals *gc_field_listsQ_Optionals;
typedef struct gc_field_listsQ_Point *gc_field_listsQ_Point;
typedef struct gc_field_listsQ_Holder *gc_field_listsQ_Holder;
typedef struct gc_field_listsQ_IntHolder *gc_field_listsQ_IntHolder;
typedef struct gc_field_listsQ_OptHolder *gc_field_listsQ_OptHolder;
typedef struct gc_field_listsQ_Pair *gc_field_listsQ_Pair;
typedef struct gc_field_listsQ_Flags *gc_field_listsQ_Flags;
typedef struct gc_field_listsQ_Wide *gc_field_listsQ_Wide;
typedef struct gc_field_listsQ_SubOptionals *gc_field_listsQ_SubOptionals;
typedef struct gc_field_listsQ_Fault *gc_field_listsQ_Fault;
typedef struct gc_field_listsQ_Native *gc_field_listsQ_Native;
struct gc_field_listsQ_ScalarsG_class {
    char *$name;
    GC_word $GCdescr;
    int $class_id;
    $SuperG_class $superclass;
    B_NoneType (*__init__) (gc_field_listsQ_Scalars, int64_t, B_str);
    void (*__serialize__) (gc_field_listsQ_Scalars, $Serial$state);
    gc_field_listsQ_Scalars (*__deserialize__) (gc_field_listsQ_Scalars, $Serial$state);
    B_value (*__get_attr__) (gc_field_listsQ_Scalars, B_str);
    B_NoneType (*G_init) (gc_field_listsQ_Scalars);
};
struct gc_field_listsQ_Scalars {
    struct gc_field_listsQ_ScalarsG_class *$class;
    B_str s;
    int64_t i;
    double f;
    bool b;
};
#define gc_field_listsQ_ScalarsG_GCFIELDS($F, $X) \
    $F(struct gc_field_listsQ_Scalars, s, $X) \
    $F(struct gc_field_listsQ_Scalars, i, $X) \
    $F(struct gc_field_listsQ_Scalars, f, $X) \
    $F(struct gc_field_listsQ_Scalars, b, $X)
#define gc_field_listsQ_ScalarsG_GCKIND ACTON_GC_KIND(struct gc_field_listsQ_Scalars, gc_field_listsQ_ScalarsG_GCFIELDS)
struct gc_field_listsQ_FixedG_class {
    char *$name;
    GC_word $GCdescr;
    int $class_id;
    $SuperG_class $superclass;
    B_NoneType (*__init__) (gc_field_listsQ_Fixed, B_str);
    void (*__serialize__) (gc_field_listsQ_Fixed, $Serial$state);
    gc_field_listsQ_Fixed (*__deserialize__) (gc_field_listsQ_Fixed, $Serial$state);
    B_value (*__get_attr__) (gc_field_listsQ_Fixed, B_str);
    B_NoneType (*G_init) (gc_field_listsQ_Fixed);
};
struct gc_field_listsQ_Fixed {
    struct gc_field_listsQ_FixedG_class *$class;
    B_str s;
    int8_t a;
    int16_t b;
    int32_t c;
    uint8_t d;
    uint16_t e;
    uint32_t f;
    uint64_t g;
    uint8_t h;
};
#define gc_field_listsQ_FixedG_GCFIELDS($F, $X) \
    $F(struct gc_field_listsQ_Fixed, s, $X) \
    $F(struct gc_field_listsQ_Fixed, a, $X) \
    $F(struct gc_field_listsQ_Fixed, b, $X) \
    $F(struct gc_field_listsQ_Fixed, c, $X) \
    $F(struct gc_field_listsQ_Fixed, d, $X) \
    $F(struct gc_field_listsQ_Fixed, e, $X) \
    $F(struct gc_field_listsQ_Fixed, f, $X) \
    $F(struct gc_field_listsQ_Fixed, g, $X) \
    $F(struct gc_field_listsQ_Fixed, h, $X)
#define gc_field_listsQ_FixedG_GCKIND ACTON_GC_KIND(struct gc_field_listsQ_Fixed, gc_field_listsQ_FixedG_GCFIELDS)
struct gc_field_listsQ_OptionalsG_class {
    char *$name;
    GC_word $GCdescr;
    int $class_id;
    $SuperG_class $superclass;
    B_NoneType (*__init__) (gc_field_listsQ_Optionals, B_str);
    void (*__serialize__) (gc_field_listsQ_Optionals, $Serial$state);
    gc_field_listsQ_Optionals (*__deserialize__) (gc_field_listsQ_Optionals, $Serial$state);
    B_value (*__get_attr__) (gc_field_listsQ_Optionals, B_str);
    B_NoneType (*G_init) (gc_field_listsQ_Optionals);
};
#define gc_field_listsQ_OptionalsG_optional_layout_oi uint64_t $optional_gc_field_listsQ_Optionals_0; int64_t oi;
#define gc_field_listsQ_OptionalsG_optional_get_oi($receiver) ({ gc_field_listsQ_Optionals $opt_obj = ($receiver); B_optional_int_load_packed(&$opt_obj->oi, &$opt_obj->$optional_gc_field_listsQ_Optionals_0, (UINT64_C(1) << 0)); })
#define gc_field_listsQ_OptionalsG_optional_box_oi($receiver) B_optional_int_box(gc_field_listsQ_OptionalsG_optional_get_oi($receiver))
#define gc_field_listsQ_OptionalsG_optional_set_oi($receiver, $input) do { __auto_type $opt_value = ($input); gc_field_listsQ_Optionals $opt_obj = ($receiver); B_optional_int_store_packed(&$opt_obj->oi, &$opt_obj->$optional_gc_field_listsQ_Optionals_0, (UINT64_C(1) << 0), $opt_value); } while (0)
#define gc_field_listsQ_OptionalsG_optional_init_oi($receiver) ((gc_field_listsQ_Optionals)($receiver))->$optional_gc_field_listsQ_Optionals_0 = 0
#define gc_field_listsQ_OptionalsG_optional_layout_of double of;
#define gc_field_listsQ_OptionalsG_optional_get_of($receiver) ({ gc_field_listsQ_Optionals $opt_obj = ($receiver); B_optional_float_load_packed(&$opt_obj->of, &$opt_obj->$optional_gc_field_listsQ_Optionals_0, (UINT64_C(1) << 1)); })
#define gc_field_listsQ_OptionalsG_optional_box_of($receiver) B_optional_float_box(gc_field_listsQ_OptionalsG_optional_get_of($receiver))
#define gc_field_listsQ_OptionalsG_optional_set_of($receiver, $input) do { __auto_type $opt_value = ($input); gc_field_listsQ_Optionals $opt_obj = ($receiver); B_optional_float_store_packed(&$opt_obj->of, &$opt_obj->$optional_gc_field_listsQ_Optionals_0, (UINT64_C(1) << 1), $opt_value); } while (0)
#define gc_field_listsQ_OptionalsG_optional_init_of($receiver) ((void)0)
#define gc_field_listsQ_OptionalsG_optional_layout_ob bool ob;
#define gc_field_listsQ_OptionalsG_optional_get_ob($receiver) ({ gc_field_listsQ_Optionals $opt_obj = ($receiver); B_optional_bool_load_packed(&$opt_obj->ob, &$opt_obj->$optional_gc_field_listsQ_Optionals_0, (UINT64_C(1) << 2)); })
#define gc_field_listsQ_OptionalsG_optional_box_ob($receiver) B_optional_bool_box(gc_field_listsQ_OptionalsG_optional_get_ob($receiver))
#define gc_field_listsQ_OptionalsG_optional_set_ob($receiver, $input) do { __auto_type $opt_value = ($input); gc_field_listsQ_Optionals $opt_obj = ($receiver); B_optional_bool_store_packed(&$opt_obj->ob, &$opt_obj->$optional_gc_field_listsQ_Optionals_0, (UINT64_C(1) << 2), $opt_value); } while (0)
#define gc_field_listsQ_OptionalsG_optional_init_ob($receiver) ((void)0)
#define gc_field_listsQ_OptionalsG_optional_layout_o8 uint8_t o8;
#define gc_field_listsQ_OptionalsG_optional_get_o8($receiver) ({ gc_field_listsQ_Optionals $opt_obj = ($receiver); B_optional_u8_load_packed(&$opt_obj->o8, &$opt_obj->$optional_gc_field_listsQ_Optionals_0, (UINT64_C(1) << 3)); })
#define gc_field_listsQ_OptionalsG_optional_box_o8($receiver) B_optional_u8_box(gc_field_listsQ_OptionalsG_optional_get_o8($receiver))
#define gc_field_listsQ_OptionalsG_optional_set_o8($receiver, $input) do { __auto_type $opt_value = ($input); gc_field_listsQ_Optionals $opt_obj = ($receiver); B_optional_u8_store_packed(&$opt_obj->o8, &$opt_obj->$optional_gc_field_listsQ_Optionals_0, (UINT64_C(1) << 3), $opt_value); } while (0)
#define gc_field_listsQ_OptionalsG_optional_init_o8($receiver) ((void)0)
#define gc_field_listsQ_OptionalsG_optional_init($receiver) do { gc_field_listsQ_OptionalsG_optional_init_oi($receiver); gc_field_listsQ_OptionalsG_optional_init_of($receiver); gc_field_listsQ_OptionalsG_optional_init_ob($receiver); gc_field_listsQ_OptionalsG_optional_init_o8($receiver); } while (0)
struct gc_field_listsQ_Optionals {
    struct gc_field_listsQ_OptionalsG_class *$class;
    B_str s;
    B_list ol;
    uint64_t $optional_gc_field_listsQ_Optionals_0;
    int64_t oi;
    double of;
    bool ob;
    uint8_t o8;
};
#define gc_field_listsQ_OptionalsG_GCFIELDS($F, $X) \
    $F(struct gc_field_listsQ_Optionals, s, $X) \
    $F(struct gc_field_listsQ_Optionals, ol, $X) \
    $F(struct gc_field_listsQ_Optionals, $optional_gc_field_listsQ_Optionals_0, $X) \
    $F(struct gc_field_listsQ_Optionals, oi, $X) \
    $F(struct gc_field_listsQ_Optionals, of, $X) \
    $F(struct gc_field_listsQ_Optionals, ob, $X) \
    $F(struct gc_field_listsQ_Optionals, o8, $X)
#define gc_field_listsQ_OptionalsG_GCKIND ACTON_GC_KIND(struct gc_field_listsQ_Optionals, gc_field_listsQ_OptionalsG_GCFIELDS)
struct gc_field_listsQ_PointG_class {
    char *$name;
    GC_word $GCdescr;
    int $class_id;
    $SuperG_class $superclass;
    B_NoneType (*__init__) (gc_field_listsQ_Point, int64_t);
    void (*__serialize__) (gc_field_listsQ_Point, $Serial$state);
    gc_field_listsQ_Point (*__deserialize__) (gc_field_listsQ_Point, $Serial$state);
    B_value (*__get_attr__) (gc_field_listsQ_Point, B_str);
    B_NoneType (*G_init) (gc_field_listsQ_Point);
};
struct gc_field_listsQ_Point {
    struct gc_field_listsQ_PointG_class *$class;
    int64_t x;
    double y;
};
#define gc_field_listsQ_PointG_GCFIELDS($F, $X) \
    $F(struct gc_field_listsQ_Point, x, $X) \
    $F(struct gc_field_listsQ_Point, y, $X)
#define gc_field_listsQ_PointG_GCKIND ACTON_GC_KIND(struct gc_field_listsQ_Point, gc_field_listsQ_PointG_GCFIELDS)
struct gc_field_listsQ_HolderG_class {
    char *$name;
    GC_word $GCdescr;
    int $class_id;
    $SuperG_class $superclass;
    B_NoneType (*__init__) (gc_field_listsQ_Holder, $WORD);
    void (*__serialize__) (gc_field_listsQ_Holder, $Serial$state);
    gc_field_listsQ_Holder (*__deserialize__) (gc_field_listsQ_Holder, $Serial$state);
    B_value (*__get_attr__) (gc_field_listsQ_Holder, B_str);
    B_NoneType (*G_init) (gc_field_listsQ_Holder);
};
#define gc_field_listsQ_HolderG_optional_layout_item $WORD item;
#define gc_field_listsQ_HolderG_optional_get_item($receiver) ({ gc_field_listsQ_Holder $opt_obj = ($receiver); $opt_obj->item; })
#define gc_field_listsQ_HolderG_optional_box_item($receiver) ({ gc_field_listsQ_Holder $opt_obj = ($receiver); B_optional_box_field($opt_obj->item); })
#define gc_field_listsQ_HolderG_optional_set_item($receiver, $input) do { __auto_type $opt_value = ($input); gc_field_listsQ_Holder $opt_obj = ($receiver); B_optional_store_field($opt_obj, item, $opt_value); } while (0)
#define gc_field_listsQ_HolderG_optional_init_item($receiver) ((void)0)
#define gc_field_listsQ_HolderG_optional_init($receiver) do { gc_field_listsQ_HolderG_optional_init_item($receiver); } while (0)
struct gc_field_listsQ_Holder {
    struct gc_field_listsQ_HolderG_class *$class;
    $WORD item;
    int64_t count;
};
#define gc_field_listsQ_HolderG_GCFIELDS($F, $X) \
    $F(struct gc_field_listsQ_Holder, item, $X) \
    $F(struct gc_field_listsQ_Holder, count, $X)
#define gc_field_listsQ_HolderG_GCKIND ACTON_GC_KIND(struct gc_field_listsQ_Holder, gc_field_listsQ_HolderG_GCFIELDS)
struct gc_field_listsQ_IntHolderG_class {
    char *$name;
    GC_word $GCdescr;
    int $class_id;
    $SuperG_class $superclass;
    B_NoneType (*__init__) (gc_field_listsQ_IntHolder, int64_t, B_str);
    void (*__serialize__) (gc_field_listsQ_IntHolder, $Serial$state);
    gc_field_listsQ_IntHolder (*__deserialize__) (gc_field_listsQ_IntHolder, $Serial$state);
    B_value (*__get_attr__) (gc_field_listsQ_IntHolder, B_str);
    B_NoneType (*G_init) (gc_field_listsQ_IntHolder);
};
#ifdef gc_field_listsQ_HolderG_optional_layout_item
#define gc_field_listsQ_IntHolderG_optional_layout_item gc_field_listsQ_HolderG_optional_layout_item
#define gc_field_listsQ_IntHolderG_optional_get_item($receiver) gc_field_listsQ_HolderG_optional_get_item((gc_field_listsQ_Holder)($receiver))
#define gc_field_listsQ_IntHolderG_optional_box_item($receiver) gc_field_listsQ_HolderG_optional_box_item((gc_field_listsQ_Holder)($receiver))
#define gc_field_listsQ_IntHolderG_optional_set_item($receiver, $input) gc_field_listsQ_HolderG_optional_set_item((gc_field_listsQ_Holder)($receiver), ($input))
#define gc_field_listsQ_IntHolderG_optional_init_item($receiver) gc_field_listsQ_HolderG_optional_init_item((gc_field_listsQ_Holder)($receiver))
#else
#define gc_field_listsQ_IntHolderG_optional_layout_item __typeof__(((gc_field_listsQ_Holder)0)->item) item;
#define gc_field_listsQ_IntHolderG_optional_get_item($receiver) ({ gc_field_listsQ_IntHolder $opt_obj = ($receiver); $opt_obj->item; })
#define gc_field_listsQ_IntHolderG_optional_box_item($receiver) ({ gc_field_listsQ_IntHolder $opt_obj = ($receiver); B_optional_box_field($opt_obj->item); })
#define gc_field_listsQ_IntHolderG_optional_set_item($receiver, $input) do { __auto_type $opt_value = ($input); gc_field_listsQ_IntHolder $opt_obj = ($receiver); B_optional_store_field($opt_obj, item, $opt_value); } while (0)
#define gc_field_listsQ_IntHolderG_optional_init_item($receiver) ((void)0)
#endif
#define gc_field_listsQ_IntHolderG_optional_init($receiver) do { gc_field_listsQ_IntHolderG_optional_init_item($receiver); } while (0)
struct gc_field_listsQ_IntHolder {
    struct gc_field_listsQ_IntHolderG_class *$class;
    gc_field_listsQ_IntHolderG_optional_layout_item
    int64_t count;
    B_str name;
    int64_t extra;
};
#define gc_field_listsQ_IntHolderG_GCFIELDS($F, $X) \
    gc_field_listsQ_HolderG_GCFIELDS($F, $X) \
    $F(struct gc_field_listsQ_IntHolder, name, $X) \
    $F(struct gc_field_listsQ_IntHolder, extra, $X)
#define gc_field_listsQ_IntHolderG_GCKIND ACTON_GC_KIND(struct gc_field_listsQ_IntHolder, gc_field_listsQ_IntHolderG_GCFIELDS)
struct gc_field_listsQ_OptHolderG_class {
    char *$name;
    GC_word $GCdescr;
    int $class_id;
    $SuperG_class $superclass;
    B_NoneType (*__init__) (gc_field_listsQ_OptHolder, B_int);
    void (*__serialize__) (gc_field_listsQ_OptHolder, $Serial$state);
    gc_field_listsQ_OptHolder (*__deserialize__) (gc_field_listsQ_OptHolder, $Serial$state);
    B_value (*__get_attr__) (gc_field_listsQ_OptHolder, B_str);
    B_NoneType (*G_init) (gc_field_listsQ_OptHolder);
};
#ifdef gc_field_listsQ_HolderG_optional_layout_item
#define gc_field_listsQ_OptHolderG_optional_layout_item gc_field_listsQ_HolderG_optional_layout_item
#define gc_field_listsQ_OptHolderG_optional_get_item($receiver) gc_field_listsQ_HolderG_optional_get_item((gc_field_listsQ_Holder)($receiver))
#define gc_field_listsQ_OptHolderG_optional_box_item($receiver) gc_field_listsQ_HolderG_optional_box_item((gc_field_listsQ_Holder)($receiver))
#define gc_field_listsQ_OptHolderG_optional_set_item($receiver, $input) gc_field_listsQ_HolderG_optional_set_item((gc_field_listsQ_Holder)($receiver), ($input))
#define gc_field_listsQ_OptHolderG_optional_init_item($receiver) gc_field_listsQ_HolderG_optional_init_item((gc_field_listsQ_Holder)($receiver))
#else
#define gc_field_listsQ_OptHolderG_optional_layout_item __typeof__(((gc_field_listsQ_Holder)0)->item) item;
#define gc_field_listsQ_OptHolderG_optional_get_item($receiver) ({ gc_field_listsQ_OptHolder $opt_obj = ($receiver); $opt_obj->item; })
#define gc_field_listsQ_OptHolderG_optional_box_item($receiver) ({ gc_field_listsQ_OptHolder $opt_obj = ($receiver); B_optional_box_field($opt_obj->item); })
#define gc_field_listsQ_OptHolderG_optional_set_item($receiver, $input) do { __auto_type $opt_value = ($input); gc_field_listsQ_OptHolder $opt_obj = ($receiver); B_optional_store_field($opt_obj, item, $opt_value); } while (0)
#define gc_field_listsQ_OptHolderG_optional_init_item($receiver) ((void)0)
#endif
#define gc_field_listsQ_OptHolderG_optional_layout_o uint64_t $optional_gc_field_listsQ_OptHolder_0; int64_t o;
#define gc_field_listsQ_OptHolderG_optional_get_o($receiver) ({ gc_field_listsQ_OptHolder $opt_obj = ($receiver); B_optional_int_load_packed(&$opt_obj->o, &$opt_obj->$optional_gc_field_listsQ_OptHolder_0, (UINT64_C(1) << 0)); })
#define gc_field_listsQ_OptHolderG_optional_box_o($receiver) B_optional_int_box(gc_field_listsQ_OptHolderG_optional_get_o($receiver))
#define gc_field_listsQ_OptHolderG_optional_set_o($receiver, $input) do { __auto_type $opt_value = ($input); gc_field_listsQ_OptHolder $opt_obj = ($receiver); B_optional_int_store_packed(&$opt_obj->o, &$opt_obj->$optional_gc_field_listsQ_OptHolder_0, (UINT64_C(1) << 0), $opt_value); } while (0)
#define gc_field_listsQ_OptHolderG_optional_init_o($receiver) ((gc_field_listsQ_OptHolder)($receiver))->$optional_gc_field_listsQ_OptHolder_0 = 0
#define gc_field_listsQ_OptHolderG_optional_init($receiver) do { gc_field_listsQ_OptHolderG_optional_init_item($receiver); gc_field_listsQ_OptHolderG_optional_init_o($receiver); } while (0)
struct gc_field_listsQ_OptHolder {
    struct gc_field_listsQ_OptHolderG_class *$class;
    gc_field_listsQ_OptHolderG_optional_layout_item
    int64_t count;
    uint64_t $optional_gc_field_listsQ_OptHolder_0;
    int64_t o;
};
#define gc_field_listsQ_OptHolderG_GCFIELDS($F, $X) \
    gc_field_listsQ_HolderG_GCFIELDS($F, $X) \
    $F(struct gc_field_listsQ_OptHolder, $optional_gc_field_listsQ_OptHolder_0, $X) \
    $F(struct gc_field_listsQ_OptHolder, o, $X)
#define gc_field_listsQ_OptHolderG_GCKIND ACTON_GC_KIND(struct gc_field_listsQ_OptHolder, gc_field_listsQ_OptHolderG_GCFIELDS)
struct gc_field_listsQ_PairG_class {
    char *$name;
    GC_word $GCdescr;
    int $class_id;
    $SuperG_class $superclass;
    B_NoneType (*__init__) (gc_field_listsQ_Pair, $WORD, $WORD);
    void (*__serialize__) (gc_field_listsQ_Pair, $Serial$state);
    gc_field_listsQ_Pair (*__deserialize__) (gc_field_listsQ_Pair, $Serial$state);
    B_value (*__get_attr__) (gc_field_listsQ_Pair, B_str);
    B_NoneType (*G_init) (gc_field_listsQ_Pair);
};
#define gc_field_listsQ_PairG_optional_layout_a $WORD a;
#define gc_field_listsQ_PairG_optional_get_a($receiver) ({ gc_field_listsQ_Pair $opt_obj = ($receiver); $opt_obj->a; })
#define gc_field_listsQ_PairG_optional_box_a($receiver) ({ gc_field_listsQ_Pair $opt_obj = ($receiver); B_optional_box_field($opt_obj->a); })
#define gc_field_listsQ_PairG_optional_set_a($receiver, $input) do { __auto_type $opt_value = ($input); gc_field_listsQ_Pair $opt_obj = ($receiver); B_optional_store_field($opt_obj, a, $opt_value); } while (0)
#define gc_field_listsQ_PairG_optional_init_a($receiver) ((void)0)
#define gc_field_listsQ_PairG_optional_layout_b $WORD b;
#define gc_field_listsQ_PairG_optional_get_b($receiver) ({ gc_field_listsQ_Pair $opt_obj = ($receiver); $opt_obj->b; })
#define gc_field_listsQ_PairG_optional_box_b($receiver) ({ gc_field_listsQ_Pair $opt_obj = ($receiver); B_optional_box_field($opt_obj->b); })
#define gc_field_listsQ_PairG_optional_set_b($receiver, $input) do { __auto_type $opt_value = ($input); gc_field_listsQ_Pair $opt_obj = ($receiver); B_optional_store_field($opt_obj, b, $opt_value); } while (0)
#define gc_field_listsQ_PairG_optional_init_b($receiver) ((void)0)
#define gc_field_listsQ_PairG_optional_init($receiver) do { gc_field_listsQ_PairG_optional_init_a($receiver); gc_field_listsQ_PairG_optional_init_b($receiver); } while (0)
struct gc_field_listsQ_Pair {
    struct gc_field_listsQ_PairG_class *$class;
    $WORD a;
    $WORD b;
};
#define gc_field_listsQ_PairG_GCFIELDS($F, $X) \
    $F(struct gc_field_listsQ_Pair, a, $X) \
    $F(struct gc_field_listsQ_Pair, b, $X)
#define gc_field_listsQ_PairG_GCKIND ACTON_GC_KIND(struct gc_field_listsQ_Pair, gc_field_listsQ_PairG_GCFIELDS)
struct gc_field_listsQ_FlagsG_class {
    char *$name;
    GC_word $GCdescr;
    int $class_id;
    $SuperG_class $superclass;
    B_NoneType (*__init__) (gc_field_listsQ_Flags);
    void (*__serialize__) (gc_field_listsQ_Flags, $Serial$state);
    gc_field_listsQ_Flags (*__deserialize__) (gc_field_listsQ_Flags, $Serial$state);
    B_value (*__get_attr__) (gc_field_listsQ_Flags, B_str);
    B_NoneType (*G_init) (gc_field_listsQ_Flags);
};
#ifdef gc_field_listsQ_PairG_optional_layout_a
#define gc_field_listsQ_FlagsG_optional_layout_a gc_field_listsQ_PairG_optional_layout_a
#define gc_field_listsQ_FlagsG_optional_get_a($receiver) gc_field_listsQ_PairG_optional_get_a((gc_field_listsQ_Pair)($receiver))
#define gc_field_listsQ_FlagsG_optional_box_a($receiver) gc_field_listsQ_PairG_optional_box_a((gc_field_listsQ_Pair)($receiver))
#define gc_field_listsQ_FlagsG_optional_set_a($receiver, $input) gc_field_listsQ_PairG_optional_set_a((gc_field_listsQ_Pair)($receiver), ($input))
#define gc_field_listsQ_FlagsG_optional_init_a($receiver) gc_field_listsQ_PairG_optional_init_a((gc_field_listsQ_Pair)($receiver))
#else
#define gc_field_listsQ_FlagsG_optional_layout_a __typeof__(((gc_field_listsQ_Pair)0)->a) a;
#define gc_field_listsQ_FlagsG_optional_get_a($receiver) ({ gc_field_listsQ_Flags $opt_obj = ($receiver); $opt_obj->a; })
#define gc_field_listsQ_FlagsG_optional_box_a($receiver) ({ gc_field_listsQ_Flags $opt_obj = ($receiver); B_optional_box_field($opt_obj->a); })
#define gc_field_listsQ_FlagsG_optional_set_a($receiver, $input) do { __auto_type $opt_value = ($input); gc_field_listsQ_Flags $opt_obj = ($receiver); B_optional_store_field($opt_obj, a, $opt_value); } while (0)
#define gc_field_listsQ_FlagsG_optional_init_a($receiver) ((void)0)
#endif
#ifdef gc_field_listsQ_PairG_optional_layout_b
#define gc_field_listsQ_FlagsG_optional_layout_b gc_field_listsQ_PairG_optional_layout_b
#define gc_field_listsQ_FlagsG_optional_get_b($receiver) gc_field_listsQ_PairG_optional_get_b((gc_field_listsQ_Pair)($receiver))
#define gc_field_listsQ_FlagsG_optional_box_b($receiver) gc_field_listsQ_PairG_optional_box_b((gc_field_listsQ_Pair)($receiver))
#define gc_field_listsQ_FlagsG_optional_set_b($receiver, $input) gc_field_listsQ_PairG_optional_set_b((gc_field_listsQ_Pair)($receiver), ($input))
#define gc_field_listsQ_FlagsG_optional_init_b($receiver) gc_field_listsQ_PairG_optional_init_b((gc_field_listsQ_Pair)($receiver))
#else
#define gc_field_listsQ_FlagsG_optional_layout_b __typeof__(((gc_field_listsQ_Pair)0)->b) b;
#define gc_field_listsQ_FlagsG_optional_get_b($receiver) ({ gc_field_listsQ_Flags $opt_obj = ($receiver); $opt_obj->b; })
#define gc_field_listsQ_FlagsG_optional_box_b($receiver) ({ gc_field_listsQ_Flags $opt_obj = ($receiver); B_optional_box_field($opt_obj->b); })
#define gc_field_listsQ_FlagsG_optional_set_b($receiver, $input) do { __auto_type $opt_value = ($input); gc_field_listsQ_Flags $opt_obj = ($receiver); B_optional_store_field($opt_obj, b, $opt_value); } while (0)
#define gc_field_listsQ_FlagsG_optional_init_b($receiver) ((void)0)
#endif
#define gc_field_listsQ_FlagsG_optional_init($receiver) do { gc_field_listsQ_FlagsG_optional_init_a($receiver); gc_field_listsQ_FlagsG_optional_init_b($receiver); } while (0)
struct gc_field_listsQ_Flags {
    struct gc_field_listsQ_FlagsG_class *$class;
    gc_field_listsQ_FlagsG_optional_layout_a
    gc_field_listsQ_FlagsG_optional_layout_b
};
#define gc_field_listsQ_FlagsG_GCFIELDS($F, $X) \
    gc_field_listsQ_PairG_GCFIELDS($F, $X)
#define gc_field_listsQ_FlagsG_GCKIND ACTON_GC_KIND(struct gc_field_listsQ_Flags, gc_field_listsQ_FlagsG_GCFIELDS)
struct gc_field_listsQ_WideG_class {
    char *$name;
    GC_word $GCdescr;
    int $class_id;
    $SuperG_class $superclass;
    B_NoneType (*__init__) (gc_field_listsQ_Wide, int64_t, B_str);
    void (*__serialize__) (gc_field_listsQ_Wide, $Serial$state);
    gc_field_listsQ_Wide (*__deserialize__) (gc_field_listsQ_Wide, $Serial$state);
    B_value (*__get_attr__) (gc_field_listsQ_Wide, B_str);
    B_NoneType (*G_init) (gc_field_listsQ_Wide);
};
struct gc_field_listsQ_Wide {
    struct gc_field_listsQ_WideG_class *$class;
    B_str f1;
    B_str f3;
    B_str f5;
    B_str f7;
    B_str f9;
    B_str f11;
    B_str f13;
    B_str f15;
    B_str f17;
    B_str f19;
    B_str f21;
    B_str f23;
    B_str f25;
    B_str f27;
    B_str f29;
    B_str f31;
    B_str f33;
    B_str f35;
    B_str f37;
    B_str f39;
    B_str f41;
    B_str f43;
    B_str f45;
    B_str f47;
    B_str f49;
    B_str f51;
    B_str f53;
    B_str f55;
    B_str f57;
    B_str f59;
    B_str f61;
    B_str f63;
    B_str f65;
    B_str f67;
    B_str f69;
    int64_t f0;
    int64_t f2;
    int64_t f4;
    int64_t f6;
    int64_t f8;
    int64_t f10;
    int64_t f12;
    int64_t f14;
    int64_t f16;
    int64_t f18;
    int64_t f20;
    int64_t f22;
    int64_t f24;
    int64_t f26;
    int64_t f28;
    int64_t f30;
    int64_t f32;
    int64_t f34;
    int64_t f36;
    int64_t f38;
    int64_t f40;
    int64_t f42;
    int64_t f44;
    int64_t f46;
    int64_t f48;
    int64_t f50;
    int64_t f52;
    int64_t f54;
    int64_t f56;
    int64_t f58;
    int64_t f60;
    int64_t f62;
    int64_t f64;
    int64_t f66;
    int64_t f68;
};
#define gc_field_listsQ_WideG_GCFIELDS($F, $X) \
    $F(struct gc_field_listsQ_Wide, f1, $X) \
    $F(struct gc_field_listsQ_Wide, f3, $X) \
    $F(struct gc_field_listsQ_Wide, f5, $X) \
    $F(struct gc_field_listsQ_Wide, f7, $X) \
    $F(struct gc_field_listsQ_Wide, f9, $X) \
    $F(struct gc_field_listsQ_Wide, f11, $X) \
    $F(struct gc_field_listsQ_Wide, f13, $X) \
    $F(struct gc_field_listsQ_Wide, f15, $X) \
    $F(struct gc_field_listsQ_Wide, f17, $X) \
    $F(struct gc_field_listsQ_Wide, f19, $X) \
    $F(struct gc_field_listsQ_Wide, f21, $X) \
    $F(struct gc_field_listsQ_Wide, f23, $X) \
    $F(struct gc_field_listsQ_Wide, f25, $X) \
    $F(struct gc_field_listsQ_Wide, f27, $X) \
    $F(struct gc_field_listsQ_Wide, f29, $X) \
    $F(struct gc_field_listsQ_Wide, f31, $X) \
    $F(struct gc_field_listsQ_Wide, f33, $X) \
    $F(struct gc_field_listsQ_Wide, f35, $X) \
    $F(struct gc_field_listsQ_Wide, f37, $X) \
    $F(struct gc_field_listsQ_Wide, f39, $X) \
    $F(struct gc_field_listsQ_Wide, f41, $X) \
    $F(struct gc_field_listsQ_Wide, f43, $X) \
    $F(struct gc_field_listsQ_Wide, f45, $X) \
    $F(struct gc_field_listsQ_Wide, f47, $X) \
    $F(struct gc_field_listsQ_Wide, f49, $X) \
    $F(struct gc_field_listsQ_Wide, f51, $X) \
    $F(struct gc_field_listsQ_Wide, f53, $X) \
    $F(struct gc_field_listsQ_Wide, f55, $X) \
    $F(struct gc_field_listsQ_Wide, f57, $X) \
    $F(struct gc_field_listsQ_Wide, f59, $X) \
    $F(struct gc_field_listsQ_Wide, f61, $X) \
    $F(struct gc_field_listsQ_Wide, f63, $X) \
    $F(struct gc_field_listsQ_Wide, f65, $X) \
    $F(struct gc_field_listsQ_Wide, f67, $X) \
    $F(struct gc_field_listsQ_Wide, f69, $X) \
    $F(struct gc_field_listsQ_Wide, f0, $X) \
    $F(struct gc_field_listsQ_Wide, f2, $X) \
    $F(struct gc_field_listsQ_Wide, f4, $X) \
    $F(struct gc_field_listsQ_Wide, f6, $X) \
    $F(struct gc_field_listsQ_Wide, f8, $X) \
    $F(struct gc_field_listsQ_Wide, f10, $X) \
    $F(struct gc_field_listsQ_Wide, f12, $X) \
    $F(struct gc_field_listsQ_Wide, f14, $X) \
    $F(struct gc_field_listsQ_Wide, f16, $X) \
    $F(struct gc_field_listsQ_Wide, f18, $X) \
    $F(struct gc_field_listsQ_Wide, f20, $X) \
    $F(struct gc_field_listsQ_Wide, f22, $X) \
    $F(struct gc_field_listsQ_Wide, f24, $X) \
    $F(struct gc_field_listsQ_Wide, f26, $X) \
    $F(struct gc_field_listsQ_Wide, f28, $X) \
    $F(struct gc_field_listsQ_Wide, f30, $X) \
    $F(struct gc_field_listsQ_Wide, f32, $X) \
    $F(struct gc_field_listsQ_Wide, f34, $X) \
    $F(struct gc_field_listsQ_Wide, f36, $X) \
    $F(struct gc_field_listsQ_Wide, f38, $X) \
    $F(struct gc_field_listsQ_Wide, f40, $X) \
    $F(struct gc_field_listsQ_Wide, f42, $X) \
    $F(struct gc_field_listsQ_Wide, f44, $X) \
    $F(struct gc_field_listsQ_Wide, f46, $X) \
    $F(struct gc_field_listsQ_Wide, f48, $X) \
    $F(struct gc_field_listsQ_Wide, f50, $X) \
    $F(struct gc_field_listsQ_Wide, f52, $X) \
    $F(struct gc_field_listsQ_Wide, f54, $X) \
    $F(struct gc_field_listsQ_Wide, f56, $X) \
    $F(struct gc_field_listsQ_Wide, f58, $X) \
    $F(struct gc_field_listsQ_Wide, f60, $X) \
    $F(struct gc_field_listsQ_Wide, f62, $X) \
    $F(struct gc_field_listsQ_Wide, f64, $X) \
    $F(struct gc_field_listsQ_Wide, f66, $X) \
    $F(struct gc_field_listsQ_Wide, f68, $X)
#define gc_field_listsQ_WideG_GCKIND ACTON_GC_KIND(struct gc_field_listsQ_Wide, gc_field_listsQ_WideG_GCFIELDS)
struct gc_field_listsQ_SubOptionalsG_class {
    char *$name;
    GC_word $GCdescr;
    int $class_id;
    $SuperG_class $superclass;
    B_NoneType (*__init__) (gc_field_listsQ_SubOptionals, B_str);
    void (*__serialize__) (gc_field_listsQ_SubOptionals, $Serial$state);
    gc_field_listsQ_SubOptionals (*__deserialize__) (gc_field_listsQ_SubOptionals, $Serial$state);
    B_value (*__get_attr__) (gc_field_listsQ_SubOptionals, B_str);
    B_NoneType (*G_init) (gc_field_listsQ_SubOptionals);
};
#ifdef gc_field_listsQ_OptionalsG_optional_layout_oi
#define gc_field_listsQ_SubOptionalsG_optional_layout_oi gc_field_listsQ_OptionalsG_optional_layout_oi
#define gc_field_listsQ_SubOptionalsG_optional_get_oi($receiver) gc_field_listsQ_OptionalsG_optional_get_oi((gc_field_listsQ_Optionals)($receiver))
#define gc_field_listsQ_SubOptionalsG_optional_box_oi($receiver) gc_field_listsQ_OptionalsG_optional_box_oi((gc_field_listsQ_Optionals)($receiver))
#define gc_field_listsQ_SubOptionalsG_optional_set_oi($receiver, $input) gc_field_listsQ_OptionalsG_optional_set_oi((gc_field_listsQ_Optionals)($receiver), ($input))
#define gc_field_listsQ_SubOptionalsG_optional_init_oi($receiver) gc_field_listsQ_OptionalsG_optional_init_oi((gc_field_listsQ_Optionals)($receiver))
#else
#define gc_field_listsQ_SubOptionalsG_optional_layout_oi __typeof__(((gc_field_listsQ_Optionals)0)->oi) oi;
#define gc_field_listsQ_SubOptionalsG_optional_get_oi($receiver) ({ gc_field_listsQ_SubOptionals $opt_obj = ($receiver); $opt_obj->oi; })
#define gc_field_listsQ_SubOptionalsG_optional_box_oi($receiver) ({ gc_field_listsQ_SubOptionals $opt_obj = ($receiver); B_optional_box_field($opt_obj->oi); })
#define gc_field_listsQ_SubOptionalsG_optional_set_oi($receiver, $input) do { __auto_type $opt_value = ($input); gc_field_listsQ_SubOptionals $opt_obj = ($receiver); B_optional_store_field($opt_obj, oi, $opt_value); } while (0)
#define gc_field_listsQ_SubOptionalsG_optional_init_oi($receiver) ((void)0)
#endif
#ifdef gc_field_listsQ_OptionalsG_optional_layout_of
#define gc_field_listsQ_SubOptionalsG_optional_layout_of gc_field_listsQ_OptionalsG_optional_layout_of
#define gc_field_listsQ_SubOptionalsG_optional_get_of($receiver) gc_field_listsQ_OptionalsG_optional_get_of((gc_field_listsQ_Optionals)($receiver))
#define gc_field_listsQ_SubOptionalsG_optional_box_of($receiver) gc_field_listsQ_OptionalsG_optional_box_of((gc_field_listsQ_Optionals)($receiver))
#define gc_field_listsQ_SubOptionalsG_optional_set_of($receiver, $input) gc_field_listsQ_OptionalsG_optional_set_of((gc_field_listsQ_Optionals)($receiver), ($input))
#define gc_field_listsQ_SubOptionalsG_optional_init_of($receiver) gc_field_listsQ_OptionalsG_optional_init_of((gc_field_listsQ_Optionals)($receiver))
#else
#define gc_field_listsQ_SubOptionalsG_optional_layout_of __typeof__(((gc_field_listsQ_Optionals)0)->of) of;
#define gc_field_listsQ_SubOptionalsG_optional_get_of($receiver) ({ gc_field_listsQ_SubOptionals $opt_obj = ($receiver); $opt_obj->of; })
#define gc_field_listsQ_SubOptionalsG_optional_box_of($receiver) ({ gc_field_listsQ_SubOptionals $opt_obj = ($receiver); B_optional_box_field($opt_obj->of); })
#define gc_field_listsQ_SubOptionalsG_optional_set_of($receiver, $input) do { __auto_type $opt_value = ($input); gc_field_listsQ_SubOptionals $opt_obj = ($receiver); B_optional_store_field($opt_obj, of, $opt_value); } while (0)
#define gc_field_listsQ_SubOptionalsG_optional_init_of($receiver) ((void)0)
#endif
#ifdef gc_field_listsQ_OptionalsG_optional_layout_ob
#define gc_field_listsQ_SubOptionalsG_optional_layout_ob gc_field_listsQ_OptionalsG_optional_layout_ob
#define gc_field_listsQ_SubOptionalsG_optional_get_ob($receiver) gc_field_listsQ_OptionalsG_optional_get_ob((gc_field_listsQ_Optionals)($receiver))
#define gc_field_listsQ_SubOptionalsG_optional_box_ob($receiver) gc_field_listsQ_OptionalsG_optional_box_ob((gc_field_listsQ_Optionals)($receiver))
#define gc_field_listsQ_SubOptionalsG_optional_set_ob($receiver, $input) gc_field_listsQ_OptionalsG_optional_set_ob((gc_field_listsQ_Optionals)($receiver), ($input))
#define gc_field_listsQ_SubOptionalsG_optional_init_ob($receiver) gc_field_listsQ_OptionalsG_optional_init_ob((gc_field_listsQ_Optionals)($receiver))
#else
#define gc_field_listsQ_SubOptionalsG_optional_layout_ob __typeof__(((gc_field_listsQ_Optionals)0)->ob) ob;
#define gc_field_listsQ_SubOptionalsG_optional_get_ob($receiver) ({ gc_field_listsQ_SubOptionals $opt_obj = ($receiver); $opt_obj->ob; })
#define gc_field_listsQ_SubOptionalsG_optional_box_ob($receiver) ({ gc_field_listsQ_SubOptionals $opt_obj = ($receiver); B_optional_box_field($opt_obj->ob); })
#define gc_field_listsQ_SubOptionalsG_optional_set_ob($receiver, $input) do { __auto_type $opt_value = ($input); gc_field_listsQ_SubOptionals $opt_obj = ($receiver); B_optional_store_field($opt_obj, ob, $opt_value); } while (0)
#define gc_field_listsQ_SubOptionalsG_optional_init_ob($receiver) ((void)0)
#endif
#ifdef gc_field_listsQ_OptionalsG_optional_layout_o8
#define gc_field_listsQ_SubOptionalsG_optional_layout_o8 gc_field_listsQ_OptionalsG_optional_layout_o8
#define gc_field_listsQ_SubOptionalsG_optional_get_o8($receiver) gc_field_listsQ_OptionalsG_optional_get_o8((gc_field_listsQ_Optionals)($receiver))
#define gc_field_listsQ_SubOptionalsG_optional_box_o8($receiver) gc_field_listsQ_OptionalsG_optional_box_o8((gc_field_listsQ_Optionals)($receiver))
#define gc_field_listsQ_SubOptionalsG_optional_set_o8($receiver, $input) gc_field_listsQ_OptionalsG_optional_set_o8((gc_field_listsQ_Optionals)($receiver), ($input))
#define gc_field_listsQ_SubOptionalsG_optional_init_o8($receiver) gc_field_listsQ_OptionalsG_optional_init_o8((gc_field_listsQ_Optionals)($receiver))
#else
#define gc_field_listsQ_SubOptionalsG_optional_layout_o8 __typeof__(((gc_field_listsQ_Optionals)0)->o8) o8;
#define gc_field_listsQ_SubOptionalsG_optional_get_o8($receiver) ({ gc_field_listsQ_SubOptionals $opt_obj = ($receiver); $opt_obj->o8; })
#define gc_field_listsQ_SubOptionalsG_optional_box_o8($receiver) ({ gc_field_listsQ_SubOptionals $opt_obj = ($receiver); B_optional_box_field($opt_obj->o8); })
#define gc_field_listsQ_SubOptionalsG_optional_set_o8($receiver, $input) do { __auto_type $opt_value = ($input); gc_field_listsQ_SubOptionals $opt_obj = ($receiver); B_optional_store_field($opt_obj, o8, $opt_value); } while (0)
#define gc_field_listsQ_SubOptionalsG_optional_init_o8($receiver) ((void)0)
#endif
#define gc_field_listsQ_SubOptionalsG_optional_layout_oj uint64_t $optional_gc_field_listsQ_SubOptionals_0; int64_t oj;
#define gc_field_listsQ_SubOptionalsG_optional_get_oj($receiver) ({ gc_field_listsQ_SubOptionals $opt_obj = ($receiver); B_optional_int_load_packed(&$opt_obj->oj, &$opt_obj->$optional_gc_field_listsQ_SubOptionals_0, (UINT64_C(1) << 0)); })
#define gc_field_listsQ_SubOptionalsG_optional_box_oj($receiver) B_optional_int_box(gc_field_listsQ_SubOptionalsG_optional_get_oj($receiver))
#define gc_field_listsQ_SubOptionalsG_optional_set_oj($receiver, $input) do { __auto_type $opt_value = ($input); gc_field_listsQ_SubOptionals $opt_obj = ($receiver); B_optional_int_store_packed(&$opt_obj->oj, &$opt_obj->$optional_gc_field_listsQ_SubOptionals_0, (UINT64_C(1) << 0), $opt_value); } while (0)
#define gc_field_listsQ_SubOptionalsG_optional_init_oj($receiver) ((gc_field_listsQ_SubOptionals)($receiver))->$optional_gc_field_listsQ_SubOptionals_0 = 0
#define gc_field_listsQ_SubOptionalsG_optional_init($receiver) do { gc_field_listsQ_SubOptionalsG_optional_init_oi($receiver); gc_field_listsQ_SubOptionalsG_optional_init_of($receiver); gc_field_listsQ_SubOptionalsG_optional_init_ob($receiver); gc_field_listsQ_SubOptionalsG_optional_init_o8($receiver); gc_field_listsQ_SubOptionalsG_optional_init_oj($receiver); } while (0)
struct gc_field_listsQ_SubOptionals {
    struct gc_field_listsQ_SubOptionalsG_class *$class;
    B_str s;
    B_list ol;
    gc_field_listsQ_SubOptionalsG_optional_layout_oi
    gc_field_listsQ_SubOptionalsG_optional_layout_of
    gc_field_listsQ_SubOptionalsG_optional_layout_ob
    gc_field_listsQ_SubOptionalsG_optional_layout_o8
    B_str t;
    uint64_t $optional_gc_field_listsQ_SubOptionals_0;
    int64_t oj;
};
#define gc_field_listsQ_SubOptionalsG_GCFIELDS($F, $X) \
    gc_field_listsQ_OptionalsG_GCFIELDS($F, $X) \
    $F(struct gc_field_listsQ_SubOptionals, t, $X) \
    $F(struct gc_field_listsQ_SubOptionals, $optional_gc_field_listsQ_SubOptionals_0, $X) \
    $F(struct gc_field_listsQ_SubOptionals, oj, $X)
#define gc_field_listsQ_SubOptionalsG_GCKIND ACTON_GC_KIND(struct gc_field_listsQ_SubOptionals, gc_field_listsQ_SubOptionalsG_GCFIELDS)
struct gc_field_listsQ_FaultG_class {
    char *$name;
    GC_word $GCdescr;
    int $class_id;
    $SuperG_class $superclass;
    B_NoneType (*__init__) (gc_field_listsQ_Fault, int64_t);
    void (*__serialize__) (gc_field_listsQ_Fault, $Serial$state);
    gc_field_listsQ_Fault (*__deserialize__) (gc_field_listsQ_Fault, $Serial$state);
    B_str (*_name) (gc_field_listsQ_Fault);
    B_value (*__get_attr__) (gc_field_listsQ_Fault, B_str);
    B_NoneType (*G_init) (gc_field_listsQ_Fault);
};
struct gc_field_listsQ_Fault {
    struct gc_field_listsQ_FaultG_class *$class;
    B_str error_message;
    _Atomic(B_value) _exception_show;
    int64_t code;
};
#define gc_field_listsQ_FaultG_GCFIELDS($F, $X) \
    B_ExceptionG_GCFIELDS($F, $X) \
    $F(struct gc_field_listsQ_Fault, code, $X)
#define gc_field_listsQ_FaultG_GCKIND ACTON_GC_KIND(struct gc_field_listsQ_Fault, gc_field_listsQ_FaultG_GCFIELDS)
struct gc_field_listsQ_NativeG_class {
    char *$name;
    GC_word $GCdescr;
    int $class_id;
    $SuperG_class $superclass;
    B_NoneType (*__init__) (gc_field_listsQ_Native, int64_t);
    void (*__serialize__) (gc_field_listsQ_Native, $Serial$state);
    gc_field_listsQ_Native (*__deserialize__) (gc_field_listsQ_Native, $Serial$state);
    B_value (*__get_attr__) (gc_field_listsQ_Native, B_str);
    B_NoneType (*G_init) (gc_field_listsQ_Native);
};
#define gc_field_listsQ_NativeG_GCKIND ACTON_GC_KIND(struct gc_field_listsQ_Native, gc_field_listsQ_NativeG_GCFIELDS)
extern struct gc_field_listsQ_ScalarsG_class gc_field_listsQ_ScalarsG_methods;
gc_field_listsQ_Scalars gc_field_listsQ_ScalarsG_new(int64_t, B_str);
B_value gc_field_listsQ_ScalarsD___get_attr__(gc_field_listsQ_Scalars self, B_str name);
B_NoneType gc_field_listsQ_ScalarsG_init(gc_field_listsQ_Scalars self);
B_NoneType gc_field_listsQ_ScalarsD___init__(gc_field_listsQ_Scalars self, int64_t i, B_str s);
extern struct gc_field_listsQ_FixedG_class gc_field_listsQ_FixedG_methods;
gc_field_listsQ_Fixed gc_field_listsQ_FixedG_new(B_str);
B_value gc_field_listsQ_FixedD___get_attr__(gc_field_listsQ_Fixed self, B_str name);
B_NoneType gc_field_listsQ_FixedG_init(gc_field_listsQ_Fixed self);
B_NoneType gc_field_listsQ_FixedD___init__(gc_field_listsQ_Fixed self, B_str s);
extern struct gc_field_listsQ_OptionalsG_class gc_field_listsQ_OptionalsG_methods;
gc_field_listsQ_Optionals gc_field_listsQ_OptionalsG_new(B_str);
B_value gc_field_listsQ_OptionalsD___get_attr__(gc_field_listsQ_Optionals self, B_str name);
B_NoneType gc_field_listsQ_OptionalsG_init(gc_field_listsQ_Optionals self);
B_NoneType gc_field_listsQ_OptionalsD___init__(gc_field_listsQ_Optionals self, B_str s);
extern struct gc_field_listsQ_PointG_class gc_field_listsQ_PointG_methods;
gc_field_listsQ_Point gc_field_listsQ_PointG_new(int64_t);
B_value gc_field_listsQ_PointD___get_attr__(gc_field_listsQ_Point self, B_str name);
B_NoneType gc_field_listsQ_PointG_init(gc_field_listsQ_Point self);
B_NoneType gc_field_listsQ_PointD___init__(gc_field_listsQ_Point self, int64_t x);
extern struct gc_field_listsQ_HolderG_class gc_field_listsQ_HolderG_methods;
gc_field_listsQ_Holder gc_field_listsQ_HolderG_new($WORD);
B_value gc_field_listsQ_HolderD___get_attr__(gc_field_listsQ_Holder self, B_str name);
B_NoneType gc_field_listsQ_HolderG_init(gc_field_listsQ_Holder self);
B_NoneType gc_field_listsQ_HolderD___init__(gc_field_listsQ_Holder self, $WORD item);
extern struct gc_field_listsQ_IntHolderG_class gc_field_listsQ_IntHolderG_methods;
gc_field_listsQ_IntHolder gc_field_listsQ_IntHolderG_new(int64_t, B_str);
B_value gc_field_listsQ_IntHolderD___get_attr__(gc_field_listsQ_IntHolder self, B_str name);
B_NoneType gc_field_listsQ_IntHolderG_init(gc_field_listsQ_IntHolder self);
B_NoneType gc_field_listsQ_IntHolderD___init__(gc_field_listsQ_IntHolder self, int64_t item, B_str name);
extern struct gc_field_listsQ_OptHolderG_class gc_field_listsQ_OptHolderG_methods;
gc_field_listsQ_OptHolder gc_field_listsQ_OptHolderG_new(B_int);
gc_field_listsQ_OptHolder gc_field_listsQ_OptHolderG_new_optional(B_OptionalInt G_1);
B_value gc_field_listsQ_OptHolderD___get_attr__(gc_field_listsQ_OptHolder self, B_str name);
B_NoneType gc_field_listsQ_OptHolderG_init(gc_field_listsQ_OptHolder self);
B_NoneType gc_field_listsQ_OptHolderD___init__(gc_field_listsQ_OptHolder self, B_int item);
extern struct gc_field_listsQ_PairG_class gc_field_listsQ_PairG_methods;
gc_field_listsQ_Pair gc_field_listsQ_PairG_new($WORD, $WORD);
B_value gc_field_listsQ_PairD___get_attr__(gc_field_listsQ_Pair self, B_str name);
B_NoneType gc_field_listsQ_PairG_init(gc_field_listsQ_Pair self);
B_NoneType gc_field_listsQ_PairD___init__(gc_field_listsQ_Pair self, $WORD a, $WORD b);
extern struct gc_field_listsQ_FlagsG_class gc_field_listsQ_FlagsG_methods;
gc_field_listsQ_Flags gc_field_listsQ_FlagsG_new();
B_value gc_field_listsQ_FlagsD___get_attr__(gc_field_listsQ_Flags self, B_str name);
B_NoneType gc_field_listsQ_FlagsG_init(gc_field_listsQ_Flags self);
B_NoneType gc_field_listsQ_FlagsD___init__(gc_field_listsQ_Flags self);
extern struct gc_field_listsQ_WideG_class gc_field_listsQ_WideG_methods;
gc_field_listsQ_Wide gc_field_listsQ_WideG_new(int64_t, B_str);
B_value gc_field_listsQ_WideD___get_attr__(gc_field_listsQ_Wide self, B_str name);
B_NoneType gc_field_listsQ_WideG_init(gc_field_listsQ_Wide self);
B_NoneType gc_field_listsQ_WideD___init__(gc_field_listsQ_Wide self, int64_t n, B_str s);
extern struct gc_field_listsQ_SubOptionalsG_class gc_field_listsQ_SubOptionalsG_methods;
gc_field_listsQ_SubOptionals gc_field_listsQ_SubOptionalsG_new(B_str);
B_value gc_field_listsQ_SubOptionalsD___get_attr__(gc_field_listsQ_SubOptionals self, B_str name);
B_NoneType gc_field_listsQ_SubOptionalsG_init(gc_field_listsQ_SubOptionals self);
B_NoneType gc_field_listsQ_SubOptionalsD___init__(gc_field_listsQ_SubOptionals self, B_str s);
extern struct gc_field_listsQ_FaultG_class gc_field_listsQ_FaultG_methods;
gc_field_listsQ_Fault gc_field_listsQ_FaultG_new(int64_t);
B_value gc_field_listsQ_FaultD___get_attr__(gc_field_listsQ_Fault self, B_str name);
B_NoneType gc_field_listsQ_FaultG_init(gc_field_listsQ_Fault self);
B_NoneType gc_field_listsQ_FaultD___init__(gc_field_listsQ_Fault self, int64_t code);
extern struct gc_field_listsQ_NativeG_class gc_field_listsQ_NativeG_methods;
gc_field_listsQ_Native gc_field_listsQ_NativeG_new(int64_t);
B_value gc_field_listsQ_NativeD___get_attr__(gc_field_listsQ_Native self, B_str name);
B_NoneType gc_field_listsQ_NativeG_init(gc_field_listsQ_Native self);
B_NoneType gc_field_listsQ_NativeD___init__(gc_field_listsQ_Native self, int64_t count);
$pure gc_field_listsQ_capture (int64_t, B_str);
struct gc_field_listsQ_Worker;
struct gc_field_listsQ_Counter;
typedef struct gc_field_listsQ_Worker *gc_field_listsQ_Worker;
typedef struct gc_field_listsQ_Counter *gc_field_listsQ_Counter;
struct gc_field_listsQ_WorkerG_class {
    char *$name;
    GC_word $GCdescr;
    int $class_id;
    $SuperG_class $superclass;
    B_NoneType (*__init__) (gc_field_listsQ_Worker);
    void (*__serialize__) (gc_field_listsQ_Worker, $Serial$state);
    gc_field_listsQ_Worker (*__deserialize__) (gc_field_listsQ_Worker, $Serial$state);
    B_NoneType (*__resume__) (gc_field_listsQ_Worker);
    B_NoneType (*__cleanup__) (gc_field_listsQ_Worker);
    B_Msg (*__startup__) (gc_field_listsQ_Worker);
    $R (*__startup__G_local) (gc_field_listsQ_Worker, $Cont);
    $R (*workG_local) (gc_field_listsQ_Worker, $Cont, int64_t);
    B_Msg (*work) (gc_field_listsQ_Worker, int64_t);
};
struct gc_field_listsQ_Worker {
    struct gc_field_listsQ_WorkerG_class *$class;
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
#define gc_field_listsQ_WorkerG_GCFIELDS($F, $X) \
    B_ActorG_GCFIELDS($F, $X)
#define gc_field_listsQ_WorkerG_GCKIND ACTON_GC_KIND(struct gc_field_listsQ_Worker, gc_field_listsQ_WorkerG_GCFIELDS)
struct gc_field_listsQ_CounterG_class {
    char *$name;
    GC_word $GCdescr;
    int $class_id;
    $SuperG_class $superclass;
    B_NoneType (*__init__) (gc_field_listsQ_Counter, gc_field_listsQ_Worker);
    void (*__serialize__) (gc_field_listsQ_Counter, $Serial$state);
    gc_field_listsQ_Counter (*__deserialize__) (gc_field_listsQ_Counter, $Serial$state);
    B_NoneType (*__resume__) (gc_field_listsQ_Counter);
    B_NoneType (*__cleanup__) (gc_field_listsQ_Counter);
    B_Msg (*__startup__) (gc_field_listsQ_Counter);
    $R (*__startup__G_local) (gc_field_listsQ_Counter, $Cont);
    $R (*runG_local) (gc_field_listsQ_Counter, $Cont, int64_t);
    B_Msg (*run) (gc_field_listsQ_Counter, int64_t);
};
struct gc_field_listsQ_Counter {
    struct gc_field_listsQ_CounterG_class *$class;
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
    gc_field_listsQ_Worker CounterD_gc_field_listsD_wG_capture;
    B_str label;
    int64_t count;
    double ratio;
};
#define gc_field_listsQ_CounterG_GCFIELDS($F, $X) \
    B_ActorG_GCFIELDS($F, $X) \
    $F(struct gc_field_listsQ_Counter, CounterD_gc_field_listsD_wG_capture, $X) \
    $F(struct gc_field_listsQ_Counter, label, $X) \
    $F(struct gc_field_listsQ_Counter, count, $X) \
    $F(struct gc_field_listsQ_Counter, ratio, $X)
#define gc_field_listsQ_CounterG_GCKIND ACTON_GC_KIND(struct gc_field_listsQ_Counter, gc_field_listsQ_CounterG_GCFIELDS)
gc_field_listsQ_Worker gc_field_listsQ_WorkerG_newact ();
gc_field_listsQ_Counter gc_field_listsQ_CounterG_newact (gc_field_listsQ_Worker);
extern struct gc_field_listsQ_WorkerG_class gc_field_listsQ_WorkerG_methods;
gc_field_listsQ_Worker gc_field_listsQ_WorkerG_new();
B_NoneType gc_field_listsQ_WorkerD___init__(gc_field_listsQ_Worker self);
$R gc_field_listsQ_WorkerD_workG_local(gc_field_listsQ_Worker self, $Cont C_cont, int64_t n);
B_Msg gc_field_listsQ_WorkerD_work(gc_field_listsQ_Worker self, int64_t n);
extern struct gc_field_listsQ_CounterG_class gc_field_listsQ_CounterG_methods;
gc_field_listsQ_Counter gc_field_listsQ_CounterG_new(gc_field_listsQ_Worker);
B_NoneType gc_field_listsQ_CounterD___init__(gc_field_listsQ_Counter self, gc_field_listsQ_Worker w);
$R gc_field_listsQ_CounterD_runG_local(gc_field_listsQ_Counter self, $Cont C_cont, int64_t n);
B_Msg gc_field_listsQ_CounterD_run(gc_field_listsQ_Counter self, int64_t n);
void gc_field_listsQ___init__ ();