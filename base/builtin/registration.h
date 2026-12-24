/*
 * During initialization of an Acton program we need to establish a one-to-one mapping between method tables and non-negative integers.
 * The latter are called class id's and for each object being serialized, its class id is stored together with serialization of its
 * local state. During deserialization, the class id is used to find the object's method table and hence its __deserialize__ method.
 * Builtin classes and classes in the runtime system have predefined class id's, mainly to ease debugging (e.g. to make reading
 * hexdumps of serialized files slightly less painful).
 *
 * This mechanism requires that the mapping between method tables and integers is the same in the serializing and the
 * deserializing system. This will be the case if they do registration for the same classes in the same order, typically
 * by being the same piece of software.
 */

#define UNASSIGNED -1
#define NONE_ID 0
#define ATOM_ID 1
#define INT_ID 2
#define FLOAT_ID 3
#define COMPLEX_ID 4
#define BOOL_ID 5
#define STR_ID 6
#define LIST_ID 7
#define DICT_ID 8
#define SET_ID 9
#define RANGE_ID 10
#define TUPLE_ID 11
#define BYTEARRAY_ID 12
#define BYTES_ID 13
#define ITEM_ID 14
#define MSG_ID 15
#define ACTOR_ID 16
#define CATCHER_ID 17
#define SLICE_ID 18   // Adding SLICE_ID by using a gap in the numbering...
#define CONT_ID 19
#define DONE_ID 20
#define CONSTCONT_ID 21
#define STRITERATOR_ID 22
#define LISTITERATOR_ID 23
#define DICTITERATOR_ID 24
#define VALUESITERATOR_ID 25
#define ITEMSITERATOR_ID 26
#define SETITERATOR_ID 27
#define RANGEITERATOR_ID 28
#define ENUMERATEITERATOR_ID 29
#define FILTERITERATOR_ID 30
#define MAPITERATOR_ID 31
#define ZIPITERATOR_ID 32

#define BASEEXCEPTION_ID                        33
#define     SYSTEMEXIT_ID                       34
#define     KEYBOARDINTERRUPT_ID                35
#define     EXCEPTION_ID                        36
#define         ASSERTIONERROR_ID               37
#define         LOOKUPERROR_ID                  38
#define             INDEXERROR_ID               39
#define             KEYERROR_ID                 40
#define         MEMORYERROR_ID                  41
#define         OSERROR_ID                      42
#define         RUNTIMEERROR_ID                 43
#define             NOTIMPLEMENTEDERROR_ID      44
#define         VALUEERROR_ID                   45

#define PROC_ID 46
#define ACTION_ID 47
#define MUT_ID 48
#define PURE_ID 49

#define SEQ_ID 50
#define BRK_ID 51
#define CNT_ID 52
#define RET_ID 53

#define I8_ID 54
#define I16_ID 55
#define I32_ID 56
#define I64_ID 57
#define U1_ID 58
#define U8_ID 59
#define U16_ID 60
#define U32_ID 61
#define U64_ID 62

#define BIGINT_ID 63

// Prim witness classes, witness singletons, and immutable builtin collection classes.
#define EQOPT_ID 64
#define EQTUPLE_ID 65
#define ORDTUPLE_ID 66
#define HASHABLETUPLE_ID 67
#define WEQNONE_ID 68
#define IDENTITYACTOR_ID 69
#define ISET_ID 70
#define ILIST_ID 71
#define IDICT_ID 72
#define ARRAY_ID 73
#define BITARRAY_ID 74
#define BITSET_ID 75
#define BITARRAYITERATOR_ID 76
#define BITSETITERATOR_ID 77
#define ARRAYITERATOR_ID 78

#define SHOWOPT_ID 79
#define BOOLOPT_ID 80
#define SHOWTUPLE_ID 81
#define BOOLTUPLE_ID 82
#define WSHOWNONE_ID 83
#define WBOOLNONE_ID 84
#define CPTR_ID 85

#define FLATDICT_ID 86
#define FLATDICTITERATOR_ID 87

#define ILISTITERATOR_ID 88

#define IDICTKEYSITERATOR_ID 89
#define IDICTVALUESITERATOR_ID 90
#define IDICTITEMSITERATOR_ID 91

#define ISETITERATOR_ID 92

#define BYTESITERATOR_ID 93
#define BYTEARRAYITERATOR_ID 94

#define PREASSIGNED 95


/*
 * Register the builtin classes (those with the above class id's except MSG_ID  -- CONSTCONT_ID).
 * This must be the first registration call, since it also initializes the data structures containing the mapping.
 * This call does *not* register the rts class id's MSG_ID  -- CONSTCONT_ID, which must be registered by
 * a call to register_rts in rts.h.
 */

void $register_builtin();

/*
 * Register a user defined class by supplying the address to its method table. A fresh class id is generated and
 * the internal mapping extended. Each class whose objects may be serialized must be registered.
 */
void $register($WORD meths);

/*
 * Registering a class with predetermined class id. To be used for builtin and rts classes only.
 *
 */
void $register_force(int classid, $WORD meths);

#define $GET_CLASSID(meths)  ((meths)->$class_id)

#define $GET_METHODS(classid)  (($SerializableG_class)G_methods->data[classid])

// list of method tables indexed by class_id. Only accessed via GET_METHODS above

extern B_list G_methods;

bool issubtype(int sub_id, int ancestor_id);
