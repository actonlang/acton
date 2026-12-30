#pragma once
#ifdef __linux__
#ifndef _GNU_SOURCE
#define _GNU_SOURCE 1
#endif
#endif

#include <stdlib.h>
#include <stddef.h>
#include <stdio.h>
#include <stdbool.h>
#include <stdint.h>
#include <inttypes.h>
#include <string.h>
#include <math.h>
#include <ctype.h>
#include <stdatomic.h>

#include "../rts/common.h"
#include "common.h"

// Stack representations used by CodeGen for non-throwing iterator results.
// The payload representation is fixed for the lifetime of each local.
typedef struct {
    bool just;
    $WORD val;
} $MaybeWord;

typedef struct {
    bool just;
    int64_t val;
} $MaybeI64;

typedef struct {
    bool just;
    double val;
} $MaybeF64;

struct B_NoneType;
typedef struct B_NoneType *B_NoneType;

struct B_tuple;
typedef struct B_tuple *B_tuple;

struct $Serial$state;
typedef struct $Serial$state *$Serial$state;

struct $SuperG_class;
typedef struct $SuperG_class *$SuperG_class;

struct $Super;
typedef struct $Super *$Super;

struct $SerializableG_class;
typedef struct $SerializableG_class *$SerializableG_class;

struct $Serializable;
typedef struct $Serializable  *$Serializable;

// The following declarations moved here from function.h

struct $proc;
struct $action;
struct $mut;
struct $pure;
struct $Cont;

typedef struct $proc *$proc;
typedef struct $action *$action;
typedef struct $mut *$mut;
typedef struct $pure *$pure;
typedef struct $Cont *$Cont;

enum $RTAG { $RDONE, $RFAIL, $RCONT, $RWAIT };
typedef enum $RTAG $RTAG;

struct $R {
    $RTAG tag;
    $Cont cont;
    $WORD value;
};
typedef struct $R $R;

#define $R_CONT(cont, arg)      ($R){$RCONT, (cont), ($WORD)(arg)}
#define $R_DONE(value)          ($R){$RDONE, NULL,   (value)}
#define $R_FAIL(value)          ($R){$RFAIL, NULL,   (value)}
#define $R_WAIT(cont, value)    ($R){$RWAIT, (cont), (value)}

/////////////////////////////////////////////////////////

// And the following from rts.h /////////////////////////

struct $Catcher;
typedef struct $Catcher *$Catcher;

#define $Lock                   volatile atomic_uchar

///////////////////////////////////////////////////////////

// Helpers shared with generated Zig need one external definition in
// builtin.c. Other C translation units inline the same implementation.
#ifdef ACTON_BUILTIN_IMPLEMENTATION
#define ACTON_BUILTIN_INLINE
#else
#define ACTON_BUILTIN_INLINE static inline
#endif

#include "../out/types/__builtin__.h"
#include "class_hierarchy.h"
#include "serialize.h"
#include "registration.h"
#include "exceptions.h"
#include "Iterator.h"
#include "complx.h"
#include "cell.h"
#include "none.h"
#include "slice.h"
#include "float.h"
#include "bool.h"
#include "array.h"
#include "bitarray.h"
#include "bitset.h"
#include "list.h"
#include "ilist.h"
#include "dict.h"
#include "idict.h"
#include "flatdict.h"
#include "str.h"
#include "set.h"
#include "tuple.h"
//#include "hash.h"
#include "bigint.h"
#include "hasher.h"
#include "iset.h"
#include "int.h"
#include "cptr.h"
#include "optional.h"
#include "range.h"
#include "function.h"
#include "builtin_functions.h"
#include "env.h"
#include "staticWitnesses.h"
#include "utils.h"
