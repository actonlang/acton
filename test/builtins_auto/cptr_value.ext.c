void cptr_valueQ___ext_init__() {}

// A ?cptr attribute is a void *, with no box and no presence bit
_Static_assert(__builtin_types_compatible_p(__typeof__(((cptr_valueQ_Mixed)0)->ptr), void *),
               "a ?cptr attribute is a void *");

static void *new_object(void) {
    int64_t *p = acton_malloc(64);
    *p = 64;
    return p;
}

void *cptr_valueQ_gc_object() {
    return new_object();
}

// A cptr result is never NULL
void *cptr_valueQ_c_memory() {
    void *p = malloc(64);
    if (p == NULL)
        RAISE(B_MemoryError, actStrFromCString("malloc gave no memory"));
    return p;
}

void *cptr_valueQ_maybe(bool give) {
    return give ? new_object() : NULL;
}

int64_t cptr_valueQ_size(void *p) {
    return *(int64_t *)p;
}

bool cptr_valueQ_is_null(void *p) {
    return p == NULL;
}

bool cptr_valueQ_is_null_default(void *p) {
    return p == NULL;
}
