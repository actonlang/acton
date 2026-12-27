// $Cell, a box of one value. cell.zig has its class and serialization.
struct $Cell;

typedef struct $Cell *$Cell;

struct $Cell {
    struct $CellG_class *$class;
    $WORD cell;
};
#define $CellG_GCFIELDS(F, X) F(struct $Cell, cell, X)
ACTON_GC_CHECK_FIELDS(struct $Cell, $CellG_GCFIELDS, 1);

struct $CellG_class {
    char *$name;
    GC_word $GCdescr;
    int $class_id;
    $SuperG_class $superclass;
    B_NoneType (*__init__) ($Cell, $WORD);
    void (*__serialize__) ($Cell, $Serial$state);
    $Cell (*__deserialize__) ($Cell, $Serial$state);
};

$Cell $CellG_new($WORD);

extern struct $CellG_class $CellG_methods;
