/* Acton impl hash: test-hash */
#pragma once
#include "builtin/builtin.h"
#include "rts/rts.h"
struct generic_field_storageQ_Holder;
struct generic_field_storageQ_IntHolder;
struct generic_field_storageQ_OptHolder;
struct generic_field_storageQ_Pair;
struct generic_field_storageQ_Flags;
typedef struct generic_field_storageQ_Holder *generic_field_storageQ_Holder;
typedef struct generic_field_storageQ_IntHolder *generic_field_storageQ_IntHolder;
typedef struct generic_field_storageQ_OptHolder *generic_field_storageQ_OptHolder;
typedef struct generic_field_storageQ_Pair *generic_field_storageQ_Pair;
typedef struct generic_field_storageQ_Flags *generic_field_storageQ_Flags;
struct generic_field_storageQ_HolderG_class {
    char *$name;
    GC_word $GCdescr;
    int $class_id;
    $SuperG_class $superclass;
    B_NoneType (*__init__) (generic_field_storageQ_Holder, $WORD);
    void (*__serialize__) (generic_field_storageQ_Holder, $Serial$state);
    generic_field_storageQ_Holder (*__deserialize__) (generic_field_storageQ_Holder, $Serial$state);
    B_value (*__get_attr__) (generic_field_storageQ_Holder, B_str);
    B_NoneType (*G_init) (generic_field_storageQ_Holder);
    B_NoneType (*set) (generic_field_storageQ_Holder, $WORD);
};
#define generic_field_storageQ_HolderG_optional_layout_item $WORD item;
#define generic_field_storageQ_HolderG_optional_get_item($receiver) ({ generic_field_storageQ_Holder $opt_obj = ($receiver); $opt_obj->item; })
#define generic_field_storageQ_HolderG_optional_box_item($receiver) ({ generic_field_storageQ_Holder $opt_obj = ($receiver); B_optional_box_field($opt_obj->item); })
#define generic_field_storageQ_HolderG_optional_set_item($receiver, $input) do { __auto_type $opt_value = ($input); generic_field_storageQ_Holder $opt_obj = ($receiver); B_optional_store_field($opt_obj, item, $opt_value); } while (0)
#define generic_field_storageQ_HolderG_optional_init_item($receiver) ((void)0)
#define generic_field_storageQ_HolderG_optional_init($receiver) do { generic_field_storageQ_HolderG_optional_init_item($receiver); } while (0)
struct generic_field_storageQ_Holder {
    struct generic_field_storageQ_HolderG_class *$class;
    $WORD item;
};
#define generic_field_storageQ_HolderG_GCFIELDS($F, $X) \
    $F(struct generic_field_storageQ_Holder, item, $X)
#define generic_field_storageQ_HolderG_GCKIND ACTON_GC_KIND(struct generic_field_storageQ_Holder, generic_field_storageQ_HolderG_GCFIELDS)
struct generic_field_storageQ_IntHolderG_class {
    char *$name;
    GC_word $GCdescr;
    int $class_id;
    $SuperG_class $superclass;
    B_NoneType (*__init__) (generic_field_storageQ_IntHolder, int64_t);
    void (*__serialize__) (generic_field_storageQ_IntHolder, $Serial$state);
    generic_field_storageQ_IntHolder (*__deserialize__) (generic_field_storageQ_IntHolder, $Serial$state);
    B_value (*__get_attr__) (generic_field_storageQ_IntHolder, B_str);
    B_NoneType (*G_init) (generic_field_storageQ_IntHolder);
    B_NoneType (*set) (generic_field_storageQ_IntHolder, B_int);
    int64_t (*read) (generic_field_storageQ_IntHolder);
    B_NoneType (*bump) (generic_field_storageQ_IntHolder);
};
#ifdef generic_field_storageQ_HolderG_optional_layout_item
#define generic_field_storageQ_IntHolderG_optional_layout_item generic_field_storageQ_HolderG_optional_layout_item
#define generic_field_storageQ_IntHolderG_optional_get_item($receiver) generic_field_storageQ_HolderG_optional_get_item((generic_field_storageQ_Holder)($receiver))
#define generic_field_storageQ_IntHolderG_optional_box_item($receiver) generic_field_storageQ_HolderG_optional_box_item((generic_field_storageQ_Holder)($receiver))
#define generic_field_storageQ_IntHolderG_optional_set_item($receiver, $input) generic_field_storageQ_HolderG_optional_set_item((generic_field_storageQ_Holder)($receiver), ($input))
#define generic_field_storageQ_IntHolderG_optional_init_item($receiver) generic_field_storageQ_HolderG_optional_init_item((generic_field_storageQ_Holder)($receiver))
#else
#define generic_field_storageQ_IntHolderG_optional_layout_item __typeof__(((generic_field_storageQ_Holder)0)->item) item;
#define generic_field_storageQ_IntHolderG_optional_get_item($receiver) ({ generic_field_storageQ_IntHolder $opt_obj = ($receiver); $opt_obj->item; })
#define generic_field_storageQ_IntHolderG_optional_box_item($receiver) ({ generic_field_storageQ_IntHolder $opt_obj = ($receiver); B_optional_box_field($opt_obj->item); })
#define generic_field_storageQ_IntHolderG_optional_set_item($receiver, $input) do { __auto_type $opt_value = ($input); generic_field_storageQ_IntHolder $opt_obj = ($receiver); B_optional_store_field($opt_obj, item, $opt_value); } while (0)
#define generic_field_storageQ_IntHolderG_optional_init_item($receiver) ((void)0)
#endif
#define generic_field_storageQ_IntHolderG_optional_init($receiver) do { generic_field_storageQ_IntHolderG_optional_init_item($receiver); } while (0)
struct generic_field_storageQ_IntHolder {
    struct generic_field_storageQ_IntHolderG_class *$class;
    generic_field_storageQ_IntHolderG_optional_layout_item
};
#define generic_field_storageQ_IntHolderG_GCFIELDS($F, $X) \
    generic_field_storageQ_HolderG_GCFIELDS($F, $X)
#define generic_field_storageQ_IntHolderG_GCKIND ACTON_GC_KIND(struct generic_field_storageQ_IntHolder, generic_field_storageQ_IntHolderG_GCFIELDS)
struct generic_field_storageQ_OptHolderG_class {
    char *$name;
    GC_word $GCdescr;
    int $class_id;
    $SuperG_class $superclass;
    B_NoneType (*__init__) (generic_field_storageQ_OptHolder, B_int);
    void (*__serialize__) (generic_field_storageQ_OptHolder, $Serial$state);
    generic_field_storageQ_OptHolder (*__deserialize__) (generic_field_storageQ_OptHolder, $Serial$state);
    B_value (*__get_attr__) (generic_field_storageQ_OptHolder, B_str);
    B_NoneType (*G_init) (generic_field_storageQ_OptHolder);
    B_NoneType (*set) (generic_field_storageQ_OptHolder, B_int);
};
#ifdef generic_field_storageQ_HolderG_optional_layout_item
#define generic_field_storageQ_OptHolderG_optional_layout_item generic_field_storageQ_HolderG_optional_layout_item
#define generic_field_storageQ_OptHolderG_optional_get_item($receiver) generic_field_storageQ_HolderG_optional_get_item((generic_field_storageQ_Holder)($receiver))
#define generic_field_storageQ_OptHolderG_optional_box_item($receiver) generic_field_storageQ_HolderG_optional_box_item((generic_field_storageQ_Holder)($receiver))
#define generic_field_storageQ_OptHolderG_optional_set_item($receiver, $input) generic_field_storageQ_HolderG_optional_set_item((generic_field_storageQ_Holder)($receiver), ($input))
#define generic_field_storageQ_OptHolderG_optional_init_item($receiver) generic_field_storageQ_HolderG_optional_init_item((generic_field_storageQ_Holder)($receiver))
#else
#define generic_field_storageQ_OptHolderG_optional_layout_item __typeof__(((generic_field_storageQ_Holder)0)->item) item;
#define generic_field_storageQ_OptHolderG_optional_get_item($receiver) ({ generic_field_storageQ_OptHolder $opt_obj = ($receiver); $opt_obj->item; })
#define generic_field_storageQ_OptHolderG_optional_box_item($receiver) ({ generic_field_storageQ_OptHolder $opt_obj = ($receiver); B_optional_box_field($opt_obj->item); })
#define generic_field_storageQ_OptHolderG_optional_set_item($receiver, $input) do { __auto_type $opt_value = ($input); generic_field_storageQ_OptHolder $opt_obj = ($receiver); B_optional_store_field($opt_obj, item, $opt_value); } while (0)
#define generic_field_storageQ_OptHolderG_optional_init_item($receiver) ((void)0)
#endif
#define generic_field_storageQ_OptHolderG_optional_init($receiver) do { generic_field_storageQ_OptHolderG_optional_init_item($receiver); } while (0)
struct generic_field_storageQ_OptHolder {
    struct generic_field_storageQ_OptHolderG_class *$class;
    generic_field_storageQ_OptHolderG_optional_layout_item
};
#define generic_field_storageQ_OptHolderG_GCFIELDS($F, $X) \
    generic_field_storageQ_HolderG_GCFIELDS($F, $X)
#define generic_field_storageQ_OptHolderG_GCKIND ACTON_GC_KIND(struct generic_field_storageQ_OptHolder, generic_field_storageQ_OptHolderG_GCFIELDS)
struct generic_field_storageQ_PairG_class {
    char *$name;
    GC_word $GCdescr;
    int $class_id;
    $SuperG_class $superclass;
    B_NoneType (*__init__) (generic_field_storageQ_Pair, $WORD, $WORD);
    void (*__serialize__) (generic_field_storageQ_Pair, $Serial$state);
    generic_field_storageQ_Pair (*__deserialize__) (generic_field_storageQ_Pair, $Serial$state);
    B_value (*__get_attr__) (generic_field_storageQ_Pair, B_str);
    B_NoneType (*G_init) (generic_field_storageQ_Pair);
    $WORD (*second) (generic_field_storageQ_Pair);
};
#define generic_field_storageQ_PairG_optional_layout_a $WORD a;
#define generic_field_storageQ_PairG_optional_get_a($receiver) ({ generic_field_storageQ_Pair $opt_obj = ($receiver); $opt_obj->a; })
#define generic_field_storageQ_PairG_optional_box_a($receiver) ({ generic_field_storageQ_Pair $opt_obj = ($receiver); B_optional_box_field($opt_obj->a); })
#define generic_field_storageQ_PairG_optional_set_a($receiver, $input) do { __auto_type $opt_value = ($input); generic_field_storageQ_Pair $opt_obj = ($receiver); B_optional_store_field($opt_obj, a, $opt_value); } while (0)
#define generic_field_storageQ_PairG_optional_init_a($receiver) ((void)0)
#define generic_field_storageQ_PairG_optional_layout_b $WORD b;
#define generic_field_storageQ_PairG_optional_get_b($receiver) ({ generic_field_storageQ_Pair $opt_obj = ($receiver); $opt_obj->b; })
#define generic_field_storageQ_PairG_optional_box_b($receiver) ({ generic_field_storageQ_Pair $opt_obj = ($receiver); B_optional_box_field($opt_obj->b); })
#define generic_field_storageQ_PairG_optional_set_b($receiver, $input) do { __auto_type $opt_value = ($input); generic_field_storageQ_Pair $opt_obj = ($receiver); B_optional_store_field($opt_obj, b, $opt_value); } while (0)
#define generic_field_storageQ_PairG_optional_init_b($receiver) ((void)0)
#define generic_field_storageQ_PairG_optional_init($receiver) do { generic_field_storageQ_PairG_optional_init_a($receiver); generic_field_storageQ_PairG_optional_init_b($receiver); } while (0)
struct generic_field_storageQ_Pair {
    struct generic_field_storageQ_PairG_class *$class;
    $WORD a;
    $WORD b;
};
#define generic_field_storageQ_PairG_GCFIELDS($F, $X) \
    $F(struct generic_field_storageQ_Pair, a, $X) \
    $F(struct generic_field_storageQ_Pair, b, $X)
#define generic_field_storageQ_PairG_GCKIND ACTON_GC_KIND(struct generic_field_storageQ_Pair, generic_field_storageQ_PairG_GCFIELDS)
struct generic_field_storageQ_FlagsG_class {
    char *$name;
    GC_word $GCdescr;
    int $class_id;
    $SuperG_class $superclass;
    B_NoneType (*__init__) (generic_field_storageQ_Flags);
    void (*__serialize__) (generic_field_storageQ_Flags, $Serial$state);
    generic_field_storageQ_Flags (*__deserialize__) (generic_field_storageQ_Flags, $Serial$state);
    B_value (*__get_attr__) (generic_field_storageQ_Flags, B_str);
    B_NoneType (*G_init) (generic_field_storageQ_Flags);
    B_bool (*second) (generic_field_storageQ_Flags);
    bool (*both) (generic_field_storageQ_Flags);
};
#ifdef generic_field_storageQ_PairG_optional_layout_a
#define generic_field_storageQ_FlagsG_optional_layout_a generic_field_storageQ_PairG_optional_layout_a
#define generic_field_storageQ_FlagsG_optional_get_a($receiver) generic_field_storageQ_PairG_optional_get_a((generic_field_storageQ_Pair)($receiver))
#define generic_field_storageQ_FlagsG_optional_box_a($receiver) generic_field_storageQ_PairG_optional_box_a((generic_field_storageQ_Pair)($receiver))
#define generic_field_storageQ_FlagsG_optional_set_a($receiver, $input) generic_field_storageQ_PairG_optional_set_a((generic_field_storageQ_Pair)($receiver), ($input))
#define generic_field_storageQ_FlagsG_optional_init_a($receiver) generic_field_storageQ_PairG_optional_init_a((generic_field_storageQ_Pair)($receiver))
#else
#define generic_field_storageQ_FlagsG_optional_layout_a __typeof__(((generic_field_storageQ_Pair)0)->a) a;
#define generic_field_storageQ_FlagsG_optional_get_a($receiver) ({ generic_field_storageQ_Flags $opt_obj = ($receiver); $opt_obj->a; })
#define generic_field_storageQ_FlagsG_optional_box_a($receiver) ({ generic_field_storageQ_Flags $opt_obj = ($receiver); B_optional_box_field($opt_obj->a); })
#define generic_field_storageQ_FlagsG_optional_set_a($receiver, $input) do { __auto_type $opt_value = ($input); generic_field_storageQ_Flags $opt_obj = ($receiver); B_optional_store_field($opt_obj, a, $opt_value); } while (0)
#define generic_field_storageQ_FlagsG_optional_init_a($receiver) ((void)0)
#endif
#ifdef generic_field_storageQ_PairG_optional_layout_b
#define generic_field_storageQ_FlagsG_optional_layout_b generic_field_storageQ_PairG_optional_layout_b
#define generic_field_storageQ_FlagsG_optional_get_b($receiver) generic_field_storageQ_PairG_optional_get_b((generic_field_storageQ_Pair)($receiver))
#define generic_field_storageQ_FlagsG_optional_box_b($receiver) generic_field_storageQ_PairG_optional_box_b((generic_field_storageQ_Pair)($receiver))
#define generic_field_storageQ_FlagsG_optional_set_b($receiver, $input) generic_field_storageQ_PairG_optional_set_b((generic_field_storageQ_Pair)($receiver), ($input))
#define generic_field_storageQ_FlagsG_optional_init_b($receiver) generic_field_storageQ_PairG_optional_init_b((generic_field_storageQ_Pair)($receiver))
#else
#define generic_field_storageQ_FlagsG_optional_layout_b __typeof__(((generic_field_storageQ_Pair)0)->b) b;
#define generic_field_storageQ_FlagsG_optional_get_b($receiver) ({ generic_field_storageQ_Flags $opt_obj = ($receiver); $opt_obj->b; })
#define generic_field_storageQ_FlagsG_optional_box_b($receiver) ({ generic_field_storageQ_Flags $opt_obj = ($receiver); B_optional_box_field($opt_obj->b); })
#define generic_field_storageQ_FlagsG_optional_set_b($receiver, $input) do { __auto_type $opt_value = ($input); generic_field_storageQ_Flags $opt_obj = ($receiver); B_optional_store_field($opt_obj, b, $opt_value); } while (0)
#define generic_field_storageQ_FlagsG_optional_init_b($receiver) ((void)0)
#endif
#define generic_field_storageQ_FlagsG_optional_init($receiver) do { generic_field_storageQ_FlagsG_optional_init_a($receiver); generic_field_storageQ_FlagsG_optional_init_b($receiver); } while (0)
struct generic_field_storageQ_Flags {
    struct generic_field_storageQ_FlagsG_class *$class;
    generic_field_storageQ_FlagsG_optional_layout_a
    generic_field_storageQ_FlagsG_optional_layout_b
};
#define generic_field_storageQ_FlagsG_GCFIELDS($F, $X) \
    generic_field_storageQ_PairG_GCFIELDS($F, $X)
#define generic_field_storageQ_FlagsG_GCKIND ACTON_GC_KIND(struct generic_field_storageQ_Flags, generic_field_storageQ_FlagsG_GCFIELDS)
extern struct generic_field_storageQ_HolderG_class generic_field_storageQ_HolderG_methods;
generic_field_storageQ_Holder generic_field_storageQ_HolderG_new($WORD);
B_value generic_field_storageQ_HolderD___get_attr__(generic_field_storageQ_Holder self, B_str name);
B_NoneType generic_field_storageQ_HolderG_init(generic_field_storageQ_Holder self);
B_NoneType generic_field_storageQ_HolderD___init__(generic_field_storageQ_Holder self, $WORD item);
B_NoneType generic_field_storageQ_HolderD_set(generic_field_storageQ_Holder self, $WORD x);
extern struct generic_field_storageQ_IntHolderG_class generic_field_storageQ_IntHolderG_methods;
generic_field_storageQ_IntHolder generic_field_storageQ_IntHolderG_new(int64_t);
B_value generic_field_storageQ_IntHolderD___get_attr__(generic_field_storageQ_IntHolder self, B_str name);
B_NoneType generic_field_storageQ_IntHolderG_init(generic_field_storageQ_IntHolder self);
B_NoneType generic_field_storageQ_IntHolderD___init__(generic_field_storageQ_IntHolder self, int64_t item);
int64_t generic_field_storageQ_IntHolderD_read(generic_field_storageQ_IntHolder self);
B_NoneType generic_field_storageQ_IntHolderD_bump(generic_field_storageQ_IntHolder self);
extern struct generic_field_storageQ_OptHolderG_class generic_field_storageQ_OptHolderG_methods;
generic_field_storageQ_OptHolder generic_field_storageQ_OptHolderG_new(B_int);
generic_field_storageQ_OptHolder generic_field_storageQ_OptHolderG_new_optional(B_OptionalInt G_1);
B_value generic_field_storageQ_OptHolderD___get_attr__(generic_field_storageQ_OptHolder self, B_str name);
B_NoneType generic_field_storageQ_OptHolderG_init(generic_field_storageQ_OptHolder self);
B_NoneType generic_field_storageQ_OptHolderD___init__(generic_field_storageQ_OptHolder self, B_int item);
extern struct generic_field_storageQ_PairG_class generic_field_storageQ_PairG_methods;
generic_field_storageQ_Pair generic_field_storageQ_PairG_new($WORD, $WORD);
B_value generic_field_storageQ_PairD___get_attr__(generic_field_storageQ_Pair self, B_str name);
B_NoneType generic_field_storageQ_PairG_init(generic_field_storageQ_Pair self);
B_NoneType generic_field_storageQ_PairD___init__(generic_field_storageQ_Pair self, $WORD a, $WORD b);
$WORD generic_field_storageQ_PairD_second(generic_field_storageQ_Pair self);
extern struct generic_field_storageQ_FlagsG_class generic_field_storageQ_FlagsG_methods;
generic_field_storageQ_Flags generic_field_storageQ_FlagsG_new();
B_value generic_field_storageQ_FlagsD___get_attr__(generic_field_storageQ_Flags self, B_str name);
B_NoneType generic_field_storageQ_FlagsG_init(generic_field_storageQ_Flags self);
B_NoneType generic_field_storageQ_FlagsD___init__(generic_field_storageQ_Flags self);
bool generic_field_storageQ_FlagsD_both(generic_field_storageQ_Flags self);
void generic_field_storageQ___init__ ();