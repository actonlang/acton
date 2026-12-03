// The builtin cptr, see cptr.h

// str and repr never show the address, so that they are the same in every run
static struct B_str B_cptr_text = {&B_strG_methods, 9, 9, (unsigned char *)"cptr(...)"};

// The row holds a zero word, see $val_size
void B_cptrD___serialize__(B_cptr self, $Serial$state state) {
    $val_serialize(CPTR_ID, &self->val, state);
}

// A pointer comes back NULL, and the box of NULL is None
B_cptr B_cptrD___deserialize__(B_cptr self, $Serial$state state) {
    $val_deserialize(state);
    return B_None;
}

B_str B_cptr_str(B_cptr self) {
    return &B_cptr_text;
}

B_str B_cptr_repr(B_cptr self) {
    return &B_cptr_text;
}

// None for NULL, otherwise a box from acton_malloc, which the collector scans,
// so that the box of a pointer to GC memory keeps that memory alive
B_cptr toB_cptr(void *p) {
    if (p == NULL)
        return B_None;
    B_cptr res = acton_malloc(sizeof(struct B_cptr));
    res->$class = &B_cptrG_methods;
    res->val = p;
    return res;
}

// NULL for None
void *fromB_cptr(B_cptr p) {
    return p == B_None ? NULL : p->val;
}

// B_EqD_cptr ////////////////////////////////////////////////////////////////////////////////////////

bool B_EqD_cptrD___eq__(B_EqD_cptr wit, B_cptr a, B_cptr b) {
    return a->val == b->val;
}

// Show protocol entry points
B_DEFINE_SHOW(cptr)
