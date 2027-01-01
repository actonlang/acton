void str_concat_nodesQ___ext_init__() {}

// The copy limit of str.zig: every node holds more bytes than this
#define COPY_LIMIT 1024

int64_t str_concat_nodesQ_node_depth(B_str s) {
    return s->bytes != NULL ? 0 : ((B_strN)s)->depth;
}

int64_t str_concat_nodesQ_bytes_node_depth(B_bytes b) {
    return b->bytes != NULL ? 0 : ((B_bytesN)b)->depth;
}

// A set of node pointers, on malloc memory
typedef struct {
    uintptr_t *slots;
    int64_t cap;
    int64_t n;
} node_set;

static void node_set_init(node_set *set) {
    set->cap = 1024;
    set->n = 0;
    set->slots = calloc(set->cap, sizeof(uintptr_t));
}

static int64_t node_set_slot(uintptr_t *slots, int64_t cap, uintptr_t p) {
    uint64_t h = (uint64_t)p * 0x9e3779b97f4a7c15ULL;
    int64_t i = (int64_t)(h >> 32) & (cap - 1);
    while (slots[i] != 0 && slots[i] != p)
        i = (i + 1) & (cap - 1);
    return i;
}

static bool node_set_has(node_set *set, void *p) {
    return set->slots[node_set_slot(set->slots, set->cap, (uintptr_t)p)] != 0;
}

// Adds p; false when p was in the set already
static bool node_set_add(node_set *set, void *p) {
    int64_t i = node_set_slot(set->slots, set->cap, (uintptr_t)p);
    if (set->slots[i] != 0)
        return false;
    set->slots[i] = (uintptr_t)p;
    set->n++;
    if (2 * set->n > set->cap) {
        int64_t cap = 2 * set->cap;
        uintptr_t *slots = calloc(cap, sizeof(uintptr_t));
        for (int64_t k = 0; k < set->cap; k++) {
            if (set->slots[k] != 0)
                slots[node_set_slot(slots, cap, set->slots[k])] = set->slots[k];
        }
        free(set->slots);
        set->slots = slots;
        set->cap = cap;
    }
    return true;
}

// The number of chars in the n bytes at p, or -1 if they are not valid UTF-8
// on their own: a char cut at either end, or a byte that starts no char
static int64_t utf8_chars(const unsigned char *p, int64_t n) {
    int64_t chars = 0;
    int64_t i = 0;
    while (i < n) {
        unsigned char c = p[i];
        int len = c < 0x80 ? 1 : c < 0xc0 ? -1 : c < 0xe0 ? 2 : c < 0xf0 ? 3 : c < 0xf8 ? 4 : -1;
        if (len < 0 || i + len > n)
            return -1;
        for (int k = 1; k < len; k++) {
            if ((p[i + k] & 0xc0) != 0x80)
                return -1;
        }
        i += len;
        chars++;
    }
    return chars;
}

// NULL when the nodes of s keep their rules, else the rule that one breaks,
// with the depth of s in *depth. A value that seen holds was checked
// already, so a subtree that nodes share is checked once.
static const char *check_str(node_set *seen, B_str s, int64_t *depth) {
    if (!node_set_add(seen, s)) {
        *depth = s->bytes != NULL ? 0 : ((B_strN)s)->depth;
        return NULL;
    }
    if (s->$class != &B_strG_methods)
        return "a value of another class";
    if (s->bytes != NULL) {
        int64_t chars = utf8_chars(s->bytes, s->nbytes);
        if (chars < 0)
            return "a leaf that is not valid UTF-8 on its own";
        if (chars != s->nchars)
            return "a leaf whose nchars is wrong";
        *depth = 0;
        return NULL;
    }
    B_strN n = (B_strN)s;
    if (n->left->nbytes == 0 || n->right->nbytes == 0)
        return "an empty child";
    if (n->nbytes != n->left->nbytes + n->right->nbytes)
        return "a node whose nbytes is wrong";
    if (n->nchars != n->left->nchars + n->right->nchars)
        return "a node whose nchars is wrong";
    if (n->nbytes <= COPY_LIMIT)
        return "a node of at most the copy limit";
    int64_t dl, dr;
    const char *e = check_str(seen, n->left, &dl);
    if (e == NULL)
        e = check_str(seen, n->right, &dr);
    if (e != NULL)
        return e;
    *depth = 1 + (dl > dr ? dl : dr);
    if (n->depth != *depth)
        return "a node whose depth is wrong";
    return NULL;
}

static const char *check_bytes(node_set *seen, B_bytes b, int64_t *depth) {
    if (!node_set_add(seen, b)) {
        *depth = b->bytes != NULL ? 0 : ((B_bytesN)b)->depth;
        return NULL;
    }
    if (b->$class != &B_bytesG_methods)
        return "a value of another class";
    if (b->bytes != NULL) {
        *depth = 0;
        return NULL;
    }
    B_bytesN n = (B_bytesN)b;
    if (n->left->nbytes == 0 || n->right->nbytes == 0)
        return "an empty child";
    if (n->nbytes != n->left->nbytes + n->right->nbytes)
        return "a node whose nbytes is wrong";
    if (n->nbytes <= COPY_LIMIT)
        return "a node of at most the copy limit";
    int64_t dl, dr;
    const char *e = check_bytes(seen, n->left, &dl);
    if (e == NULL)
        e = check_bytes(seen, n->right, &dr);
    if (e != NULL)
        return e;
    *depth = 1 + (dl > dr ? dl : dr);
    if (n->depth != *depth)
        return "a node whose depth is wrong";
    return NULL;
}

B_str str_concat_nodesQ_node_check(B_str s) {
    node_set seen;
    node_set_init(&seen);
    int64_t depth;
    const char *e = check_str(&seen, s, &depth);
    free(seen.slots);
    return actStrFromCString(e != NULL ? e : "");
}

B_str str_concat_nodesQ_bytes_node_check(B_bytes b) {
    node_set seen;
    node_set_init(&seen);
    int64_t depth;
    const char *e = check_bytes(&seen, b, &depth);
    free(seen.slots);
    return actStrFromCString(e != NULL ? e : "");
}

// The form of a str: 0 a block, its header with its bytes right behind it,
// 1 a view of a block, 2 a header whose bytes lie in permanent storage, 3 a
// node, and less than 0 a header that breaks the rules of the forms
int64_t str_concat_nodesQ_str_form(B_str s) {
    if (s->bytes == NULL)
        return 3;
    if (s->bytes == (unsigned char *)s + 32)
        return GC_base(s) == (void *)s ? 0 : -1;
    if (s->base == NULL)
        return GC_base(s->bytes) == NULL ? 2 : -2;
    if (s->base->bytes != (unsigned char *)s->base + 32)
        return -3;
    return GC_base(s->bytes) == (void *)s->base ? 1 : -4;
}

int64_t str_concat_nodesQ_bytes_form(B_bytes b) {
    if (b->bytes == NULL)
        return 3;
    if (b->bytes == (unsigned char *)b + 32)
        return GC_base(b) == (void *)b ? 0 : -1;
    if (b->base == NULL)
        return GC_base(b->bytes) == NULL ? 2 : -2;
    if (b->base->bytes != (unsigned char *)b->base + 32)
        return -3;
    return GC_base(b->bytes) == (void *)b->base ? 1 : -4;
}

B_Iterator str_concat_nodesQ_restore_str_iterator(B_bytes data) {
    return (B_Iterator)B_deserialize(data);
}

static void collect_nodes(node_set *set, B_str s) {
    if (s->bytes != NULL || !node_set_add(set, s))
        return;
    collect_nodes(set, ((B_strN)s)->left);
    collect_nodes(set, ((B_strN)s)->right);
}

// The nodes of r that are not nodes of old, each counted once
static int64_t count_new(node_set *old, node_set *seen, B_str r) {
    if (r->bytes != NULL || node_set_has(old, r) || !node_set_add(seen, r))
        return 0;
    return 1 + count_new(old, seen, ((B_strN)r)->left) + count_new(old, seen, ((B_strN)r)->right);
}

// The nodes that r has and neither s nor t has: the nodes that a + of s
// and t, which gave r, allocated
int64_t str_concat_nodesQ_new_nodes(B_str r, B_str s, B_str t) {
    node_set old, seen;
    node_set_init(&old);
    node_set_init(&seen);
    collect_nodes(&old, s);
    collect_nodes(&old, t);
    int64_t n = count_new(&old, &seen, r);
    free(old.slots);
    free(seen.slots);
    return n;
}

// The leaves of s, counted once per reference
int64_t str_concat_nodesQ_leaf_count(B_str s) {
    if (s->bytes != NULL)
        return 1;
    return str_concat_nodesQ_leaf_count(((B_strN)s)->left) + str_concat_nodesQ_leaf_count(((B_strN)s)->right);
}

// The nodes of s, each counted once however many nodes share it
int64_t str_concat_nodesQ_distinct_nodes(B_str s) {
    node_set set;
    node_set_init(&set);
    collect_nodes(&set, s);
    int64_t n = set.n;
    free(set.slots);
    return n;
}

int64_t str_concat_nodesQ_bytes_leaf_count(B_bytes b) {
    if (b->bytes != NULL)
        return 1;
    return str_concat_nodesQ_bytes_leaf_count(((B_bytesN)b)->left) + str_concat_nodesQ_bytes_leaf_count(((B_bytesN)b)->right);
}

// Whether a and b are one object
bool str_concat_nodesQ_same(B_str a, B_str b) {
    return a == b;
}

bool str_concat_nodesQ_same_bytes(B_bytes a, B_bytes b) {
    return a == b;
}
