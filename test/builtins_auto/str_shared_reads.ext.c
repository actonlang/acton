void str_shared_readsQ___ext_init__() {}

static uint64_t mix(uint64_t h, uint64_t v) {
    h ^= v;
    h *= 0x100000001b3ULL;
    return h ^ (h >> 29);
}

// A checksum of everything a str holds: its header words, the nodes under
// it with their words, and every byte of its leaves
static uint64_t sum_str(B_str s, uint64_t h) {
    h = mix(h, (uint64_t)(uintptr_t)s);
    h = mix(h, (uint64_t)(uintptr_t)s->$class);
    h = mix(h, (uint64_t)s->nbytes);
    h = mix(h, (uint64_t)s->nchars);
    h = mix(h, (uint64_t)(uintptr_t)s->bytes);
    if (s->bytes == NULL) {
        B_strN n = (B_strN)s;
        h = mix(h, (uint64_t)n->depth);
        h = sum_str(n->left, h);
        return sum_str(n->right, h);
    }
    // A block's header ends before base, where its bytes start
    if (s->bytes != (unsigned char *)s + 32)
        h = mix(h, (uint64_t)(uintptr_t)s->base);
    for (int64_t i = 0; i < s->nbytes; i++)
        h = mix(h, s->bytes[i]);
    return h;
}

static uint64_t sum_bytes(B_bytes b, uint64_t h) {
    h = mix(h, (uint64_t)(uintptr_t)b);
    h = mix(h, (uint64_t)(uintptr_t)b->$class);
    h = mix(h, (uint64_t)b->nbytes);
    h = mix(h, (uint64_t)(uintptr_t)b->bytes);
    if (b->bytes == NULL) {
        B_bytesN n = (B_bytesN)b;
        h = mix(h, (uint64_t)n->depth);
        h = sum_bytes(n->left, h);
        return sum_bytes(n->right, h);
    }
    h = mix(h, (uint64_t)(uintptr_t)b->base);
    for (int64_t i = 0; i < b->nbytes; i++)
        h = mix(h, b->bytes[i]);
    return h;
}

int64_t str_shared_readsQ_checksum(B_str s) {
    return (int64_t)(sum_str(s, 0xcbf29ce484222325ULL) >> 1);
}

int64_t str_shared_readsQ_bytes_checksum(B_bytes b) {
    return (int64_t)(sum_bytes(b, 0xcbf29ce484222325ULL) >> 1);
}

int64_t str_shared_readsQ_node_depth(B_str s) {
    return s->bytes != NULL ? 0 : ((B_strN)s)->depth;
}

int64_t str_shared_readsQ_bytes_node_depth(B_bytes b) {
    return b->bytes != NULL ? 0 : ((B_bytesN)b)->depth;
}
