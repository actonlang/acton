// Super //////////////////////////////////////////////////////////////

// This is only used for typing the $superclass field in classes.

// Every class struct starts with these members. $GCdescr is a descriptor of
// the class's instances in the collector's format (gc/gc_mark.h), for the
// class kind (ACTON_GC_CLASS_KIND in rts/common.h), whose objects the
// collector scans by the descriptor that their first word leads to. Every
// class struct holds the descriptor of its instance struct. ACTON_GC_DESCRIBE
// sets it at start-up from the field list of that struct: the module
// initialization for the classes that the code generator initializes,
// $register_rts for the class structs of the RTS, and the C extension of a
// module for a class struct that it defines, as logging does for its witness.
// $register_builtin (builtin/registration.zig) sets those of the C class
// structs of base/builtin from Zig mirrors of their instance structs, and a
// class struct that Zig defines holds its descriptor from the start. The
// objects of the class kind are those allocated by their field lists
// (ACTON_GC_KIND in rts/common.h), or in Zig by their structs (kindOf in
// builtin/common.zig), with a pointer after a scalar or more than seven
// pointers before one, actors among them, and those that base allocates by
// hand in the class kind, such as messages, the construction contexts of
// the RTS, the views, nodes and iterators of str and bytes and the tables of
// dicts and sets.
// The other objects are of the normal kind, the pointer-free kind or a
// count kind, which do not read it.
//
// $GCdescr is at byte 8 because the collector also scans slots that are on
// a free list as if they held objects. Every collection marks the slots on
// the free lists of the threads, so that the sweep leaves them alone, and
// in generational mode it also makes their blocks dirty, so that the next
// minor collection scans them. In any mode a stale pointer can lead the
// collector to a free slot. The first word of a free slot holds the
// address of the next free slot, and in a kind that clears its objects the
// other words are zero. So the collector takes the next free slot for the
// class struct and reads 0 at its byte 8, a descriptor with nothing to
// scan. At byte 0 it would read the address of the slot after that one and
// take it for the length of the object. The last slot on a list has 0 in
// its first word, which the collector skips. For an offset larger than a
// pointer bdwgc tells free slots by a bitmap instead, but that bitmap does
// not work with the free lists of the threads.
struct $SuperG_class {
    char *$name;
    GC_word $GCdescr;
    int $class_id;
    $SuperG_class $superclass;
};

_Static_assert(offsetof(struct $SuperG_class, $GCdescr) == 8,
               "the GC descriptor of a class struct is at byte 8");

// The class of a table that holds the entries of a dict, set or flatdict, an
// object of the class kind too: the first two members of a class struct, and
// the number of buckets of the tables of the class. Dicts, sets and flatdicts
// each have a class for every size of table, which $register_builtin fills.
// Its descriptor is a bitmap descriptor if the entries of the table end
// within the words that one covers, or else the descriptor of the scan
// function of the table (acton_gc_scan_descriptor in rts/common.h).
struct $TableG_class {
    char *$name;
    GC_word $GCdescr;
    uint64_t size;
};
_Static_assert(offsetof(struct $TableG_class, $GCdescr) == 8,
               "the GC descriptor of a table class is at byte 8");

// Fills classes, the classes of the tables of 2^i buckets, with name and the
// descriptor of scan
void $TableG_init_classes(struct $TableG_class classes[64], char *name, GC_mark_proc scan);

// A table of size bytes of class cls, cleared but for its first word, which
// points to cls. Raises MemoryError if there is no memory for it.
void *$TableG_new(size_t size, struct $TableG_class *cls);

struct $Super {
    $SuperG_class $class;
};

/*
typedef struct $InitializableG_class *$InitializableG_class;

typedef struct $Initializable  *$Initializable;

struct $InitializableG_class {
    char *$name;
    GC_word $GCdescr;
    int $class_id;
    $SuperG_class $superclass;                   // = NULL
    B_NoneType (*__init__)($Initializable);
};

struct $Initializable {
    struct $InitializableG_class *$class;
};

extern struct $InitializableG_class $InitializableG_methods;
$Initializable $InitializableG_new();
*/

// Serializable //////////////////////////////////////////////////////

struct $SerializableG_class {
    char *$name;
    GC_word $GCdescr;
    int $class_id;
    $SuperG_class $superclass;                   // = InitializableG_methods
    B_NoneType (*__init__)($Serializable);
    void (*__serialize__)($Serializable, $Serial$state);
    $Serializable (*__deserialize__)($Serializable, $Serial$state);
};

struct $Serializable {
    struct $SerializableG_class *$class;
};
#define $SerializableG_GCFIELDS(F, X)
ACTON_GC_CHECK_FIELDS(struct $Serializable, $SerializableG_GCFIELDS, 1);

extern struct $SerializableG_class $SerializableG_methods;
  

// Stateless protocol entry points share the native, witness-free workers.
B_str B_valueD___str__(B_value);
B_str B_valueD___repr__(B_value);
B_str B_objectD___str__(B_object);
bool B_valueD___bool__(B_value);
bool B_objectD___bool__(B_object);
#define B_DEFINE_SHOW(T) \
    B_str B_ShowD_##T##D___str__(B_ShowD_##T witness, B_##T self) { \
        return B_##T##_str(self); \
    } \
    B_str B_ShowD_##T##D___repr__(B_ShowD_##T witness, B_##T self) { \
        return B_##T##_repr(self); \
    }

#define B_DEFINE_BOOL(T) \
    bool B_BoolD_##T##D___bool__(B_BoolD_##T witness, B_##T self) { \
        return B_##T##_bool(self); \
    }
