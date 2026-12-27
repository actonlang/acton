

// Types for serialization ////////////////////////////////////////////////////////////////////////////

// The serialization of an Acton object/value is a linked list of $ROW:s.
// serialize.zig defines what this header declares, but $total_rowsize, which
// rts/rts.c defines.


typedef struct $ROW *$ROW;

struct $ROW {
    $ROW next;
    int class_id;
    int blob_size;
    $WORD blob[];
};

//typedef struct $Serial$state *$Serial$state;

struct $Serial$state {
    char *$name;
    B_dict done;
    $WORD (*globmap)($WORD);
    int64_t row_no;
    $ROW row;
    $ROW fst; //not used in deserialization
};

// small-step helpers for defining serializations //////////////////////////////////////////////////

void $step_serialize($WORD self, $Serial$state state);
$WORD $step_deserialize($Serial$state state);
// $DREGISTER in common.h, for Zig outside base, which cannot use the macro
void $dregister($WORD obj, $Serial$state state);

void $val_serialize(int class_id, $WORD val, $Serial$state state);
$WORD $val_deserialize($Serial$state state);

$ROW $add_header(int class_id, int64_t blob_size, $Serial$state state);

// Shared codecs for compiler-generated closures. Offsets and scalar sizes are
// computed by the C compiler; REF fields traverse the ordinary object graph.
#define $CLOSURE_REF 0

// Compile-time guards for field arrays shared by different typed closures.
#define $CLOSURE_FIELD_EQ(c1, f1, c2, f2) \
    (offsetof(struct c1, f1) == offsetof(struct c2, f2) && \
     sizeof(((c1)0)->f1) == sizeof(((c2)0)->f2))

struct $ClosureField {
    size_t offset;
    size_t size;
    int class_id;
};

// The struct of a closure: its size, its class, the kind that
// $closure_deserialize allocates it in, <C>G_GCKIND, and its captures
struct $ClosureLayout {
    size_t size;
    $SerializableG_class methods;
    int kind;
    size_t field_count;
    const struct $ClosureField *fields;
};

void $closure_serialize($WORD self, const struct $ClosureLayout *layout, $Serial$state state);
$WORD $closure_deserialize($WORD self, const struct $ClosureLayout *layout, $Serial$state state);

// top-level functions for serialization of an object ////////////////////////////////////////////////

int64_t $total_rowsize($ROW);

$ROW $serialize($Serializable s, $WORD (*globmap)($WORD));
$ROW $glob_serialize($Serializable s, $WORD (*globmap)($WORD));

$Serializable $deserialize($ROW row, $WORD (*globmap)($WORD));
$Serializable $glob_deserialize($Serializable s, $ROW row, $WORD (*globmap)($WORD));
