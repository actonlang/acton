#include <gc/gc_mark.h>

void str_viewsQ___ext_init__() {}

// The form of a str: 0 a block, its header with its bytes right behind it,
// of the pointer-free kind, 1 a view of a block, of the class kind, 2 a
// header whose bytes lie in permanent storage: static, borrowed, of the
// pointer-free kind, or a view, of the class kind. Negative when its fields
// or its kind do not fit its form.
int64_t str_viewsQ_str_form(B_str s) {
    int kind = GC_base(s) == NULL ? -1 : GC_get_kind_and_size(s, NULL);
    if (s->bytes == (unsigned char *)s + 32) {
        if (GC_base(s) != (void *)s)
            return -1;
        return kind == GC_I_PTRFREE ? 0 : -5;
    }
    if (s->base == NULL) {
        if (GC_base(s->bytes) != NULL)
            return -2;
        return kind == -1 || kind == GC_I_PTRFREE || kind == ACTON_GC_CLASS_KIND ? 2 : -6;
    }
    // A view's base is the block that its bytes lie in, never another view
    if (s->base->bytes != (unsigned char *)s->base + 32)
        return -3;
    if (GC_base(s->bytes) != (void *)s->base)
        return -4;
    if (kind != ACTON_GC_CLASS_KIND)
        return -7;
    // A view holds the word under a node's right, which the descriptor of
    // its class names, as zero
    if (GC_size(s) < offsetof(struct B_strN, right) + sizeof(void *) || ((B_strN)s)->right != NULL)
        return -8;
    return 1;
}

int64_t str_viewsQ_bytes_form(B_bytes b) {
    int kind = GC_base(b) == NULL ? -1 : GC_get_kind_and_size(b, NULL);
    if (b->bytes == (unsigned char *)b + 32) {
        if (GC_base(b) != (void *)b)
            return -1;
        return kind == GC_I_PTRFREE ? 0 : -5;
    }
    if (b->base == NULL) {
        if (GC_base(b->bytes) != NULL)
            return -2;
        return kind == -1 || kind == GC_I_PTRFREE || kind == ACTON_GC_CLASS_KIND ? 2 : -6;
    }
    if (b->base->bytes != (unsigned char *)b->base + 32)
        return -3;
    if (GC_base(b->bytes) != (void *)b->base)
        return -4;
    if (kind != ACTON_GC_CLASS_KIND)
        return -7;
    // A view holds the word under a node's right, which the descriptor of
    // its class names, as zero
    if (GC_size(b) < offsetof(struct B_bytesN, right) + sizeof(void *) || ((B_bytesN)b)->right != NULL)
        return -8;
    return 1;
}

// Whether the bytes of a and b lie in the same block
bool str_viewsQ_same_block(B_str a, B_str b) {
    return GC_base(a->bytes) != NULL && GC_base(a->bytes) == GC_base(b->bytes);
}

bool str_viewsQ_same_bytes_block(B_bytes a, B_bytes b) {
    return GC_base(a->bytes) != NULL && GC_base(a->bytes) == GC_base(b->bytes);
}

bool str_viewsQ_same_str(B_str a, B_str b) {
    return a == b;
}

bool str_viewsQ_same_bytes(B_bytes a, B_bytes b) {
    return a == b;
}
