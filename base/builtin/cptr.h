// The builtin cptr, whose functions are in cptr.zig: a C pointer that the C
// code of a module keeps in an Acton value: the address of memory from the
// collector or from C. A cptr is never NULL, and a ?cptr is NULL for None.
// Generated code holds both as a raw void * in attributes, locals, parameters,
// results and closures, and stores one into an attribute of a heap object with
// the write barrier, as it stores an object reference. Where a value is boxed,
// in a container, a type variable or generic code, toB_cptr gives None for NULL
// and otherwise a box of the normal kind, which the collector scans whole, so
// the box keeps GC memory alive. fromB_cptr gives NULL for None. A cptr frees
// nothing.
//
// --db and serialize save a pointer as a zero word, and a restore gives NULL
// whatever the row holds, in attributes, messages and closures, and None for
// a box. An address means nothing to another process.
struct B_cptr {
    struct B_cptrG_class *$class;
    void *val;
};
#define B_cptrG_GCFIELDS(F, X) F(struct B_cptr, val, X)
ACTON_GC_CHECK_FIELDS(struct B_cptr, B_cptrG_GCFIELDS, 1);

B_cptr toB_cptr(void *p);
void *fromB_cptr(B_cptr p);

// The methods of the class, which the generated closures.inc names
void B_cptrD___serialize__(B_cptr self, $Serial$state state);
B_cptr B_cptrD___deserialize__(B_cptr self, $Serial$state state);

// str and repr, for the Show witness and for the data of log records
B_str B_cptr_str(B_cptr self);
B_str B_cptr_repr(B_cptr self);
