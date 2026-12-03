void cptr_importQ_nativeQ___ext_init__() {}

void *cptr_importQ_nativeQ__alloc() {
    int64_t *p = acton_malloc(64);
    *p = 64;
    return p;
}

int64_t cptr_importQ_nativeQ__size(void *p) {
    return *(int64_t *)p;
}

void *cptr_importQ_nativeQ_handle() {
    return cptr_importQ_nativeQ__alloc();
}

void *cptr_importQ_nativeQ_maybe(bool give) {
    return give ? cptr_importQ_nativeQ__alloc() : NULL;
}

// An action of an actor takes a raw void *, NULL for None
B_NoneType cptr_importQ_nativeQ_send(cptr_importQ_nativeQ_Sink s, bool give) {
    s->$class->take(s, give ? cptr_importQ_nativeQ__alloc() : NULL);
    return B_None;
}

// An action value takes a box, None for NULL
B_NoneType cptr_importQ_nativeQ_send_value($action a, bool give) {
    a->$class->__asyn__(a, toB_cptr(give ? cptr_importQ_nativeQ__alloc() : NULL));
    return B_None;
}
