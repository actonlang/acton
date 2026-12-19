/* Acton impl hash: test-hash */
#include "rts/common.h"
#include "out/types/generic_field_storage.h"
ACTON_GC_CHECK_FIELDS(struct generic_field_storageQ_Holder, generic_field_storageQ_HolderG_GCFIELDS, 1);
ACTON_GC_CHECK_FIELDS(struct generic_field_storageQ_IntHolder, generic_field_storageQ_IntHolderG_GCFIELDS, 1);
ACTON_GC_CHECK_FIELDS(struct generic_field_storageQ_OptHolder, generic_field_storageQ_OptHolderG_GCFIELDS, 1);
ACTON_GC_CHECK_FIELDS(struct generic_field_storageQ_Pair, generic_field_storageQ_PairG_GCFIELDS, 1);
ACTON_GC_CHECK_FIELDS(struct generic_field_storageQ_Flags, generic_field_storageQ_FlagsG_GCFIELDS, 1);
B_value generic_field_storageQ_HolderD___get_attr__ (generic_field_storageQ_Holder self, B_str name) {
    if (name->nbytes == sizeof("item") - 1 && memcmp(name->str, "item", sizeof("item") - 1) == 0) {
        return (B_value)(self->item);
    }
    return B_None;
}
B_NoneType generic_field_storageQ_HolderG_init (generic_field_storageQ_Holder self) {
    return B_None;
}
#line 11 "test/src/generic_field_storage.act"
B_NoneType generic_field_storageQ_HolderD___init__ (generic_field_storageQ_Holder self, $WORD item) {
    #line 12 "test/src/generic_field_storage.act"
    ((generic_field_storageQ_Holder)(self))->item = item;
    return B_None;
}
#line 14 "test/src/generic_field_storage.act"
B_NoneType generic_field_storageQ_HolderD_set (generic_field_storageQ_Holder self, $WORD x) {
    ACTON_STORE_ATTR(((generic_field_storageQ_Holder)(self)), item, x);
    return B_None;
}
void generic_field_storageQ_HolderD___serialize__ (generic_field_storageQ_Holder self, $Serial$state state) {
    $step_serialize(self->item, state);
}
generic_field_storageQ_Holder generic_field_storageQ_HolderD___deserialize__ (generic_field_storageQ_Holder self, $Serial$state state) {
    $WORD $tmp;
    if (!self) {
        self = acton_new(sizeof(struct generic_field_storageQ_Holder), &generic_field_storageQ_HolderG_methods, generic_field_storageQ_HolderG_GCKIND);
        generic_field_storageQ_HolderG_optional_init(self);
        if (!state) {
            return self;
        }
        $DREGISTER(self, state);
    }
    ACTON_STORE_ATTR(self, item, $step_deserialize(state));
    return self;
}
generic_field_storageQ_Holder generic_field_storageQ_HolderG_new($WORD G_1) {
    generic_field_storageQ_Holder $tmp = acton_new(sizeof(struct generic_field_storageQ_Holder), &generic_field_storageQ_HolderG_methods, generic_field_storageQ_HolderG_GCKIND);
    generic_field_storageQ_HolderG_optional_init($tmp);
    generic_field_storageQ_HolderG_methods.G_init($tmp);
    generic_field_storageQ_HolderG_methods.__init__($tmp, G_1);
    return $tmp;
}
struct generic_field_storageQ_HolderG_class generic_field_storageQ_HolderG_methods;
B_value generic_field_storageQ_IntHolderD___get_attr__ (generic_field_storageQ_IntHolder self, B_str name) {
    if (name->nbytes == sizeof("item") - 1 && memcmp(name->str, "item", sizeof("item") - 1) == 0) {
        return (B_value)(self->item);
    }
    return B_None;
}
B_NoneType generic_field_storageQ_IntHolderG_init (generic_field_storageQ_IntHolder self) {
    ((B_NoneType (*) (generic_field_storageQ_Holder))generic_field_storageQ_HolderG_methods.G_init)(((generic_field_storageQ_Holder)self));
    return B_None;
}
#line 18 "test/src/generic_field_storage.act"
B_NoneType generic_field_storageQ_IntHolderD___init__ (generic_field_storageQ_IntHolder self, int64_t item) {
    #line 19 "test/src/generic_field_storage.act"
    ((B_NoneType (*) (generic_field_storageQ_Holder, B_int))generic_field_storageQ_HolderG_methods.__init__)(((generic_field_storageQ_Holder)self), toB_int(item));
    return B_None;
}
#line 21 "test/src/generic_field_storage.act"
int64_t generic_field_storageQ_IntHolderD_read (generic_field_storageQ_IntHolder self) {
    #line 22 "test/src/generic_field_storage.act"
    return ((B_int)((generic_field_storageQ_IntHolder)(self))->item)->val;
}
#line 24 "test/src/generic_field_storage.act"
B_NoneType generic_field_storageQ_IntHolderD_bump (generic_field_storageQ_IntHolder self) {
    ACTON_STORE_ATTR(((generic_field_storageQ_IntHolder)(self)), item, toB_int((((int64_t)(((B_int)((generic_field_storageQ_IntHolder)(self))->item)->val + 1LL)))));
    return B_None;
}
void generic_field_storageQ_IntHolderD___serialize__ (generic_field_storageQ_IntHolder self, $Serial$state state) {
    $step_serialize(self->item, state);
}
generic_field_storageQ_IntHolder generic_field_storageQ_IntHolderD___deserialize__ (generic_field_storageQ_IntHolder self, $Serial$state state) {
    $WORD $tmp;
    if (!self) {
        self = acton_new(sizeof(struct generic_field_storageQ_IntHolder), &generic_field_storageQ_IntHolderG_methods, generic_field_storageQ_IntHolderG_GCKIND);
        generic_field_storageQ_IntHolderG_optional_init(self);
        if (!state) {
            return self;
        }
        $DREGISTER(self, state);
    }
    ACTON_STORE_ATTR(self, item, $step_deserialize(state));
    return self;
}
generic_field_storageQ_IntHolder generic_field_storageQ_IntHolderG_new(int64_t G_1) {
    generic_field_storageQ_IntHolder $tmp = acton_new(sizeof(struct generic_field_storageQ_IntHolder), &generic_field_storageQ_IntHolderG_methods, generic_field_storageQ_IntHolderG_GCKIND);
    generic_field_storageQ_IntHolderG_optional_init($tmp);
    generic_field_storageQ_IntHolderG_methods.G_init($tmp);
    generic_field_storageQ_IntHolderG_methods.__init__($tmp, G_1);
    return $tmp;
}
struct generic_field_storageQ_IntHolderG_class generic_field_storageQ_IntHolderG_methods;
#line 28 "test/src/generic_field_storage.act"
static B_NoneType generic_field_storageQ_OptHolderD___init___optional (generic_field_storageQ_OptHolder self, B_OptionalInt item) {
    #line 29 "test/src/generic_field_storage.act"
    ((generic_field_storageQ_OptHolder)(self))->item = B_optional_int_box(item);
    return B_None;
}
B_value generic_field_storageQ_OptHolderD___get_attr__ (generic_field_storageQ_OptHolder self, B_str name) {
    if (name->nbytes == sizeof("item") - 1 && memcmp(name->str, "item", sizeof("item") - 1) == 0) {
        return (B_value)(self->item);
    }
    return B_None;
}
B_NoneType generic_field_storageQ_OptHolderG_init (generic_field_storageQ_OptHolder self) {
    ((B_NoneType (*) (generic_field_storageQ_Holder))generic_field_storageQ_HolderG_methods.G_init)(((generic_field_storageQ_Holder)self));
    return B_None;
}
B_NoneType generic_field_storageQ_OptHolderD___init__ (generic_field_storageQ_OptHolder self, B_int item) {
    return generic_field_storageQ_OptHolderD___init___optional(self, B_optional_int_from_box(item));
}
void generic_field_storageQ_OptHolderD___serialize__ (generic_field_storageQ_OptHolder self, $Serial$state state) {
    $step_serialize(self->item, state);
}
generic_field_storageQ_OptHolder generic_field_storageQ_OptHolderD___deserialize__ (generic_field_storageQ_OptHolder self, $Serial$state state) {
    $WORD $tmp;
    if (!self) {
        self = acton_new(sizeof(struct generic_field_storageQ_OptHolder), &generic_field_storageQ_OptHolderG_methods, generic_field_storageQ_OptHolderG_GCKIND);
        generic_field_storageQ_OptHolderG_optional_init(self);
        if (!state) {
            return self;
        }
        $DREGISTER(self, state);
    }
    ACTON_STORE_ATTR(self, item, $step_deserialize(state));
    return self;
}
generic_field_storageQ_OptHolder generic_field_storageQ_OptHolderG_new(B_int G_1) {
    generic_field_storageQ_OptHolder $tmp = acton_new(sizeof(struct generic_field_storageQ_OptHolder), &generic_field_storageQ_OptHolderG_methods, generic_field_storageQ_OptHolderG_GCKIND);
    generic_field_storageQ_OptHolderG_optional_init($tmp);
    generic_field_storageQ_OptHolderG_methods.G_init($tmp);
    generic_field_storageQ_OptHolderG_methods.__init__($tmp, G_1);
    return $tmp;
}
generic_field_storageQ_OptHolder generic_field_storageQ_OptHolderG_new_optional(B_OptionalInt G_1) {
    generic_field_storageQ_OptHolder $tmp = acton_new(sizeof(struct generic_field_storageQ_OptHolder), &generic_field_storageQ_OptHolderG_methods, generic_field_storageQ_OptHolderG_GCKIND);
    generic_field_storageQ_OptHolderG_optional_init($tmp);
    generic_field_storageQ_OptHolderG_methods.G_init($tmp);
    generic_field_storageQ_OptHolderD___init___optional($tmp, G_1);
    return $tmp;
}
struct generic_field_storageQ_OptHolderG_class generic_field_storageQ_OptHolderG_methods;
B_value generic_field_storageQ_PairD___get_attr__ (generic_field_storageQ_Pair self, B_str name) {
    if (name->nbytes == sizeof("a") - 1 && memcmp(name->str, "a", sizeof("a") - 1) == 0) {
        return (B_value)(self->a);
    }
    if (name->nbytes == sizeof("b") - 1 && memcmp(name->str, "b", sizeof("b") - 1) == 0) {
        return (B_value)(self->b);
    }
    return B_None;
}
B_NoneType generic_field_storageQ_PairG_init (generic_field_storageQ_Pair self) {
    return B_None;
}
#line 35 "test/src/generic_field_storage.act"
B_NoneType generic_field_storageQ_PairD___init__ (generic_field_storageQ_Pair self, $WORD a, $WORD b) {
    #line 36 "test/src/generic_field_storage.act"
    ((generic_field_storageQ_Pair)(self))->a = a;
    #line 37 "test/src/generic_field_storage.act"
    ((generic_field_storageQ_Pair)(self))->b = b;
    return B_None;
}
#line 39 "test/src/generic_field_storage.act"
$WORD generic_field_storageQ_PairD_second (generic_field_storageQ_Pair self) {
    #line 40 "test/src/generic_field_storage.act"
    return ((generic_field_storageQ_Pair)(self))->b;
}
void generic_field_storageQ_PairD___serialize__ (generic_field_storageQ_Pair self, $Serial$state state) {
    $step_serialize(self->a, state);
    $step_serialize(self->b, state);
}
generic_field_storageQ_Pair generic_field_storageQ_PairD___deserialize__ (generic_field_storageQ_Pair self, $Serial$state state) {
    $WORD $tmp;
    if (!self) {
        self = acton_new(sizeof(struct generic_field_storageQ_Pair), &generic_field_storageQ_PairG_methods, generic_field_storageQ_PairG_GCKIND);
        generic_field_storageQ_PairG_optional_init(self);
        if (!state) {
            return self;
        }
        $DREGISTER(self, state);
    }
    ACTON_STORE_ATTR(self, a, $step_deserialize(state));
    ACTON_STORE_ATTR(self, b, $step_deserialize(state));
    return self;
}
generic_field_storageQ_Pair generic_field_storageQ_PairG_new($WORD G_1, $WORD G_2) {
    generic_field_storageQ_Pair $tmp = acton_new(sizeof(struct generic_field_storageQ_Pair), &generic_field_storageQ_PairG_methods, generic_field_storageQ_PairG_GCKIND);
    generic_field_storageQ_PairG_optional_init($tmp);
    generic_field_storageQ_PairG_methods.G_init($tmp);
    generic_field_storageQ_PairG_methods.__init__($tmp, G_1, G_2);
    return $tmp;
}
struct generic_field_storageQ_PairG_class generic_field_storageQ_PairG_methods;
B_value generic_field_storageQ_FlagsD___get_attr__ (generic_field_storageQ_Flags self, B_str name) {
    if (name->nbytes == sizeof("a") - 1 && memcmp(name->str, "a", sizeof("a") - 1) == 0) {
        return (B_value)(self->a);
    }
    if (name->nbytes == sizeof("b") - 1 && memcmp(name->str, "b", sizeof("b") - 1) == 0) {
        return (B_value)(self->b);
    }
    return B_None;
}
B_NoneType generic_field_storageQ_FlagsG_init (generic_field_storageQ_Flags self) {
    ((B_NoneType (*) (generic_field_storageQ_Pair))generic_field_storageQ_PairG_methods.G_init)(((generic_field_storageQ_Pair)self));
    return B_None;
}
#line 43 "test/src/generic_field_storage.act"
B_NoneType generic_field_storageQ_FlagsD___init__ (generic_field_storageQ_Flags self) {
    #line 44 "test/src/generic_field_storage.act"
    ((generic_field_storageQ_Flags)(self))->a = toB_bool(true);
    #line 45 "test/src/generic_field_storage.act"
    ((generic_field_storageQ_Flags)(self))->b = toB_bool(false);
    return B_None;
}
#line 47 "test/src/generic_field_storage.act"
bool generic_field_storageQ_FlagsD_both (generic_field_storageQ_Flags self) {
    bool V_Holder_121 = ((B_bool)((generic_field_storageQ_Flags)(self))->a)->val;
    bool V_Holder_122 = ((V_Holder_121) ? ((B_bool)((generic_field_storageQ_Flags)(self))->b)->val : V_Holder_121);
    bool N_tmp = V_Holder_122;
    #line 48 "test/src/generic_field_storage.act"
    return N_tmp;
}
void generic_field_storageQ_FlagsD___serialize__ (generic_field_storageQ_Flags self, $Serial$state state) {
    $step_serialize(self->a, state);
    $step_serialize(self->b, state);
}
generic_field_storageQ_Flags generic_field_storageQ_FlagsD___deserialize__ (generic_field_storageQ_Flags self, $Serial$state state) {
    $WORD $tmp;
    if (!self) {
        self = acton_new(sizeof(struct generic_field_storageQ_Flags), &generic_field_storageQ_FlagsG_methods, generic_field_storageQ_FlagsG_GCKIND);
        generic_field_storageQ_FlagsG_optional_init(self);
        if (!state) {
            return self;
        }
        $DREGISTER(self, state);
    }
    ACTON_STORE_ATTR(self, a, $step_deserialize(state));
    ACTON_STORE_ATTR(self, b, $step_deserialize(state));
    return self;
}
generic_field_storageQ_Flags generic_field_storageQ_FlagsG_new() {
    generic_field_storageQ_Flags $tmp = acton_new(sizeof(struct generic_field_storageQ_Flags), &generic_field_storageQ_FlagsG_methods, generic_field_storageQ_FlagsG_GCKIND);
    generic_field_storageQ_FlagsG_optional_init($tmp);
    generic_field_storageQ_FlagsG_methods.G_init($tmp);
    generic_field_storageQ_FlagsG_methods.__init__($tmp);
    return $tmp;
}
struct generic_field_storageQ_FlagsG_class generic_field_storageQ_FlagsG_methods;
int generic_field_storageQ_done$ = 0;
void generic_field_storageQ___init__ () {
    if (generic_field_storageQ_done$) return;
    generic_field_storageQ_done$ = 1;
    {
        generic_field_storageQ_HolderG_methods.$name = "generic_field_storageQ_Holder";
        ACTON_GC_DESCRIBE(&generic_field_storageQ_HolderG_methods, struct generic_field_storageQ_Holder, generic_field_storageQ_HolderG_GCFIELDS);
        generic_field_storageQ_HolderG_methods.$superclass = ($SuperG_class)&B_objectG_methods;
        generic_field_storageQ_HolderG_methods.__get_attr__ = (B_value (*) (generic_field_storageQ_Holder, B_str))generic_field_storageQ_HolderD___get_attr__;
        generic_field_storageQ_HolderG_methods.G_init = (B_NoneType (*) (generic_field_storageQ_Holder))generic_field_storageQ_HolderG_init;
        generic_field_storageQ_HolderG_methods.__init__ = (B_NoneType (*) (generic_field_storageQ_Holder, $WORD))generic_field_storageQ_HolderD___init__;
        generic_field_storageQ_HolderG_methods.set = (B_NoneType (*) (generic_field_storageQ_Holder, $WORD))generic_field_storageQ_HolderD_set;
        generic_field_storageQ_HolderG_methods.__serialize__ = generic_field_storageQ_HolderD___serialize__;
        generic_field_storageQ_HolderG_methods.__deserialize__ = generic_field_storageQ_HolderD___deserialize__;
        $register(&generic_field_storageQ_HolderG_methods);
    }
    {
        generic_field_storageQ_IntHolderG_methods.$name = "generic_field_storageQ_IntHolder";
        ACTON_GC_DESCRIBE(&generic_field_storageQ_IntHolderG_methods, struct generic_field_storageQ_IntHolder, generic_field_storageQ_IntHolderG_GCFIELDS);
        generic_field_storageQ_IntHolderG_methods.$superclass = ($SuperG_class)&generic_field_storageQ_HolderG_methods;
        generic_field_storageQ_IntHolderG_methods.set = (B_NoneType (*) (generic_field_storageQ_IntHolder, B_int))generic_field_storageQ_HolderG_methods.set;
        generic_field_storageQ_IntHolderG_methods.__get_attr__ = (B_value (*) (generic_field_storageQ_IntHolder, B_str))generic_field_storageQ_IntHolderD___get_attr__;
        generic_field_storageQ_IntHolderG_methods.G_init = (B_NoneType (*) (generic_field_storageQ_IntHolder))generic_field_storageQ_IntHolderG_init;
        generic_field_storageQ_IntHolderG_methods.__init__ = (B_NoneType (*) (generic_field_storageQ_IntHolder, int64_t))generic_field_storageQ_IntHolderD___init__;
        generic_field_storageQ_IntHolderG_methods.read = (int64_t (*) (generic_field_storageQ_IntHolder))generic_field_storageQ_IntHolderD_read;
        generic_field_storageQ_IntHolderG_methods.bump = (B_NoneType (*) (generic_field_storageQ_IntHolder))generic_field_storageQ_IntHolderD_bump;
        generic_field_storageQ_IntHolderG_methods.__serialize__ = generic_field_storageQ_IntHolderD___serialize__;
        generic_field_storageQ_IntHolderG_methods.__deserialize__ = generic_field_storageQ_IntHolderD___deserialize__;
        $register(&generic_field_storageQ_IntHolderG_methods);
    }
    {
        generic_field_storageQ_OptHolderG_methods.$name = "generic_field_storageQ_OptHolder";
        ACTON_GC_DESCRIBE(&generic_field_storageQ_OptHolderG_methods, struct generic_field_storageQ_OptHolder, generic_field_storageQ_OptHolderG_GCFIELDS);
        generic_field_storageQ_OptHolderG_methods.$superclass = ($SuperG_class)&generic_field_storageQ_HolderG_methods;
        generic_field_storageQ_OptHolderG_methods.set = (B_NoneType (*) (generic_field_storageQ_OptHolder, B_int))generic_field_storageQ_HolderG_methods.set;
        generic_field_storageQ_OptHolderG_methods.__get_attr__ = (B_value (*) (generic_field_storageQ_OptHolder, B_str))generic_field_storageQ_OptHolderD___get_attr__;
        generic_field_storageQ_OptHolderG_methods.G_init = (B_NoneType (*) (generic_field_storageQ_OptHolder))generic_field_storageQ_OptHolderG_init;
        generic_field_storageQ_OptHolderG_methods.__init__ = (B_NoneType (*) (generic_field_storageQ_OptHolder, B_int))generic_field_storageQ_OptHolderD___init__;
        generic_field_storageQ_OptHolderG_methods.__serialize__ = generic_field_storageQ_OptHolderD___serialize__;
        generic_field_storageQ_OptHolderG_methods.__deserialize__ = generic_field_storageQ_OptHolderD___deserialize__;
        $register(&generic_field_storageQ_OptHolderG_methods);
    }
    {
        generic_field_storageQ_PairG_methods.$name = "generic_field_storageQ_Pair";
        ACTON_GC_DESCRIBE(&generic_field_storageQ_PairG_methods, struct generic_field_storageQ_Pair, generic_field_storageQ_PairG_GCFIELDS);
        generic_field_storageQ_PairG_methods.$superclass = ($SuperG_class)&B_objectG_methods;
        generic_field_storageQ_PairG_methods.__get_attr__ = (B_value (*) (generic_field_storageQ_Pair, B_str))generic_field_storageQ_PairD___get_attr__;
        generic_field_storageQ_PairG_methods.G_init = (B_NoneType (*) (generic_field_storageQ_Pair))generic_field_storageQ_PairG_init;
        generic_field_storageQ_PairG_methods.__init__ = (B_NoneType (*) (generic_field_storageQ_Pair, $WORD, $WORD))generic_field_storageQ_PairD___init__;
        generic_field_storageQ_PairG_methods.second = ($WORD (*) (generic_field_storageQ_Pair))generic_field_storageQ_PairD_second;
        generic_field_storageQ_PairG_methods.__serialize__ = generic_field_storageQ_PairD___serialize__;
        generic_field_storageQ_PairG_methods.__deserialize__ = generic_field_storageQ_PairD___deserialize__;
        $register(&generic_field_storageQ_PairG_methods);
    }
    {
        generic_field_storageQ_FlagsG_methods.$name = "generic_field_storageQ_Flags";
        ACTON_GC_DESCRIBE(&generic_field_storageQ_FlagsG_methods, struct generic_field_storageQ_Flags, generic_field_storageQ_FlagsG_GCFIELDS);
        generic_field_storageQ_FlagsG_methods.$superclass = ($SuperG_class)&generic_field_storageQ_PairG_methods;
        generic_field_storageQ_FlagsG_methods.second = (B_bool (*) (generic_field_storageQ_Flags))generic_field_storageQ_PairG_methods.second;
        generic_field_storageQ_FlagsG_methods.__get_attr__ = (B_value (*) (generic_field_storageQ_Flags, B_str))generic_field_storageQ_FlagsD___get_attr__;
        generic_field_storageQ_FlagsG_methods.G_init = (B_NoneType (*) (generic_field_storageQ_Flags))generic_field_storageQ_FlagsG_init;
        generic_field_storageQ_FlagsG_methods.__init__ = (B_NoneType (*) (generic_field_storageQ_Flags))generic_field_storageQ_FlagsD___init__;
        generic_field_storageQ_FlagsG_methods.both = (bool (*) (generic_field_storageQ_Flags))generic_field_storageQ_FlagsD_both;
        generic_field_storageQ_FlagsG_methods.__serialize__ = generic_field_storageQ_FlagsD___serialize__;
        generic_field_storageQ_FlagsG_methods.__deserialize__ = generic_field_storageQ_FlagsD___deserialize__;
        $register(&generic_field_storageQ_FlagsG_methods);
    }
}