#pragma once

// The witnesses that the compiler makes for optional values and tuples, those
// of None, IdentityActor and $ASSERT, which builtin_functions.zig defines,
// with print and sorted, which the generated __builtin__.h declares.
// ../c_checks.zig checks these declarations against builtin_functions.zig.

// EqOpt //////////////////////////////////////////////////////

struct $EqOpt;
typedef struct $EqOpt *$EqOpt;

struct $EqOptG_class {
    char *$name;
    GC_word $GCdescr;
    int $class_id;
    $SuperG_class $superclass;
    void (*__init__)($EqOpt, B_Eq);
    void (*__serialize__)($EqOpt,$Serial$state);
    $EqOpt (*__deserialize__)($EqOpt,$Serial$state);
    bool (*__eq__)($EqOpt, $WORD, $WORD);
    bool (*__ne__)($EqOpt, $WORD, $WORD);
};

struct $EqOpt {
    struct $EqOptG_class *$class;
    B_Eq W_Eq$A;
};
#define $EqOptG_GCFIELDS(F, X) F(struct $EqOpt, W_Eq$A, X)
ACTON_GC_CHECK_FIELDS(struct $EqOpt, $EqOptG_GCFIELDS, 1);

extern struct $EqOptG_class $EqOptG_methods;
$EqOpt $EqOptG_new(B_Eq);


// EqTuple //////////////////////////////////////////////////////

struct $EqTuple;
typedef struct $EqTuple *$EqTuple;

struct $EqTupleG_class {
    char *$name;
    GC_word $GCdescr;
    int $class_id;
    $SuperG_class $superclass;
    void (*__init__)($EqTuple, B_tuple);
    void (*__serialize__)($EqTuple,$Serial$state);
    $EqTuple (*__deserialize__)($EqTuple,$Serial$state);
    bool (*__eq__)($EqTuple, $WORD, $WORD);
    bool (*__ne__)($EqTuple, $WORD, $WORD);
};

struct $EqTuple {
    struct $EqTupleG_class *$class;
    B_tuple W_Eq;
};
#define $EqTupleG_GCFIELDS(F, X) F(struct $EqTuple, W_Eq, X)
ACTON_GC_CHECK_FIELDS(struct $EqTuple, $EqTupleG_GCFIELDS, 1);

extern struct $EqTupleG_class $EqTupleG_methods;
$EqTuple $EqTupleG_new(B_tuple);


// OrdTuple //////////////////////////////////////////////////////

struct $OrdTuple;
typedef struct $OrdTuple *$OrdTuple;

struct $OrdTupleG_class {
    char *$name;
    GC_word $GCdescr;
    int $class_id;
    $SuperG_class $superclass;
    void (*__init__)($OrdTuple, B_tuple);
    void (*__serialize__)($OrdTuple,$Serial$state);
    $OrdTuple (*__deserialize__)($OrdTuple,$Serial$state);
    bool (*__eq__)($OrdTuple, $WORD, $WORD);
    bool (*__ne__)($OrdTuple, $WORD, $WORD);
    bool (*__lt__)($OrdTuple, $WORD, $WORD);
    bool (*__le__)($OrdTuple, $WORD, $WORD);
    bool (*__gt__)($OrdTuple, $WORD, $WORD);
    bool (*__ge__)($OrdTuple, $WORD, $WORD);
};

struct $OrdTuple {
    struct $OrdTupleG_class *$class;
    B_tuple W_Ord;
};
#define $OrdTupleG_GCFIELDS(F, X) F(struct $OrdTuple, W_Ord, X)
ACTON_GC_CHECK_FIELDS(struct $OrdTuple, $OrdTupleG_GCFIELDS, 1);

extern struct $OrdTupleG_class $OrdTupleG_methods;
$OrdTuple $OrdTupleG_new(B_tuple);


// HashableTuple //////////////////////////////////////////////////////

struct $HashableTuple;
typedef struct $HashableTuple *$HashableTuple;

struct $HashableTupleG_class {
    char *$name;
    GC_word $GCdescr;
    int $class_id;
    $SuperG_class $superclass;
    void (*__init__)($HashableTuple, B_tuple);
    void (*__serialize__)($HashableTuple,$Serial$state);
    $HashableTuple (*__deserialize__)($HashableTuple,$Serial$state);
    bool (*__eq__)($HashableTuple, $WORD, $WORD);
    bool (*__ne__)($HashableTuple, $WORD, $WORD);
    B_NoneType (*hash)($HashableTuple, $WORD, B_hasher);
};

struct $HashableTuple {
    struct $HashableTupleG_class *$class;
    B_tuple W_Hashable;
};
#define $HashableTupleG_GCFIELDS(F, X) F(struct $HashableTuple, W_Hashable, X)
ACTON_GC_CHECK_FIELDS(struct $HashableTuple, $HashableTupleG_GCFIELDS, 1);

extern struct $HashableTupleG_class $HashableTupleG_methods;
$HashableTuple $HashableTupleG_new(B_tuple);


// wEqNone //////////////////////////////////////////////////////

extern struct B_EqG_class $wEqNoneG_class;
extern B_Eq $wEqNone;


// Show and Bool for optional values and tuples //////////////////////////////

struct $ShowOpt;
typedef struct $ShowOpt *$ShowOpt;

struct $ShowOptG_class {
    char *$name;
    GC_word $GCdescr;
    int $class_id;
    $SuperG_class $superclass;
    void (*__init__)($ShowOpt, B_Show);
    void (*__serialize__)($ShowOpt, $Serial$state);
    $ShowOpt (*__deserialize__)($ShowOpt, $Serial$state);
    B_str (*__str__)($ShowOpt, $WORD);
    B_str (*__repr__)($ShowOpt, $WORD);
};

struct $ShowOpt {
    struct $ShowOptG_class *$class;
    B_Show W_Show;
};
#define $ShowOptG_GCFIELDS(F, X) F(struct $ShowOpt, W_Show, X)
ACTON_GC_CHECK_FIELDS(struct $ShowOpt, $ShowOptG_GCFIELDS, 1);

extern struct $ShowOptG_class $ShowOptG_methods;
$ShowOpt $ShowOptG_new(B_Show);

struct $BoolOpt;
typedef struct $BoolOpt *$BoolOpt;

struct $BoolOptG_class {
    char *$name;
    GC_word $GCdescr;
    int $class_id;
    $SuperG_class $superclass;
    void (*__init__)($BoolOpt, B_Bool);
    void (*__serialize__)($BoolOpt, $Serial$state);
    $BoolOpt (*__deserialize__)($BoolOpt, $Serial$state);
    bool (*__bool__)($BoolOpt, $WORD);
};

struct $BoolOpt {
    struct $BoolOptG_class *$class;
    B_Bool W_Bool;
};
#define $BoolOptG_GCFIELDS(F, X) F(struct $BoolOpt, W_Bool, X)
ACTON_GC_CHECK_FIELDS(struct $BoolOpt, $BoolOptG_GCFIELDS, 1);

extern struct $BoolOptG_class $BoolOptG_methods;
$BoolOpt $BoolOptG_new(B_Bool);

struct $ShowTuple;
typedef struct $ShowTuple *$ShowTuple;

struct $ShowTupleG_class {
    char *$name;
    GC_word $GCdescr;
    int $class_id;
    $SuperG_class $superclass;
    void (*__init__)($ShowTuple, B_tuple);
    void (*__serialize__)($ShowTuple, $Serial$state);
    $ShowTuple (*__deserialize__)($ShowTuple, $Serial$state);
    B_str (*__str__)($ShowTuple, $WORD);
    B_str (*__repr__)($ShowTuple, $WORD);
};

struct $ShowTuple {
    struct $ShowTupleG_class *$class;
    B_tuple W_Show;
};
#define $ShowTupleG_GCFIELDS(F, X) F(struct $ShowTuple, W_Show, X)
ACTON_GC_CHECK_FIELDS(struct $ShowTuple, $ShowTupleG_GCFIELDS, 1);

extern struct $ShowTupleG_class $ShowTupleG_methods;
$ShowTuple $ShowTupleG_new(B_tuple);
B_Show $ShowTupleJoin(B_Show, B_Show);

struct $BoolTuple;
typedef struct $BoolTuple *$BoolTuple;

struct $BoolTupleG_class {
    char *$name;
    GC_word $GCdescr;
    int $class_id;
    $SuperG_class $superclass;
    void (*__init__)($BoolTuple);
    void (*__serialize__)($BoolTuple, $Serial$state);
    $BoolTuple (*__deserialize__)($BoolTuple, $Serial$state);
    bool (*__bool__)($BoolTuple, $WORD);
};

struct $BoolTuple {
    struct $BoolTupleG_class *$class;
};
#define $BoolTupleG_GCFIELDS(F, X)
ACTON_GC_CHECK_FIELDS(struct $BoolTuple, $BoolTupleG_GCFIELDS, 1);

extern struct $BoolTupleG_class $BoolTupleG_methods;
$BoolTuple $BoolTupleG_new(void);

extern struct B_ShowG_class $wShowNoneG_class;
extern B_Show $wShowNone;
extern struct B_BoolG_class $wBoolNoneG_class;
extern B_Bool $wBoolNone;


// IdentityActor //////////////////////////////////////////////////////

struct $IdentityActor;
typedef struct $IdentityActor *$IdentityActor;

struct $IdentityActorG_class {
    char *$name;
    GC_word $GCdescr;
    int $class_id;
    $SuperG_class $superclass;
    void (*__init__)($IdentityActor);
    void (*__serialize__)($IdentityActor,$Serial$state);
    $IdentityActor (*__deserialize__)($IdentityActor,$Serial$state);
    bool (*__is__)($IdentityActor, $WORD, $WORD);
    bool (*__isnot__)($IdentityActor, $WORD, $WORD);
};

struct $IdentityActor {
    struct $IdentityActorG_class *$class;
};
#define $IdentityActorG_GCFIELDS(F, X)
ACTON_GC_CHECK_FIELDS(struct $IdentityActor, $IdentityActorG_GCFIELDS, 1);

extern struct $IdentityActorG_class $IdentityActorG_methods;
$IdentityActor $IdentityActorG_new(void);

$WORD $ASSERT(bool, B_str);

// sorted sorts by the timsort of timsort.c
void B_tim_sort(B_Ord, $WORD *, size_t);
