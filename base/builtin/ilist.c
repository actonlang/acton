// Immutable lists. A tree is a relaxed radix balanced tree (Bagwell and
// Rompf 2011; L'orange 2014) with a tail.
//
// An array, a node or a tree object is filled while a local variable holds
// it, so the stores into it need no write barrier.

static struct B_ilist ilist_empty = {&B_ilistG_methods, NULL, 0, NULL};

static void *ilist_check_alloc(void *p) {
    if (p == NULL)
        RAISE_EXC(&B_list_allocation_failed_error);
    return p;
}

static $WORD *ilist_new_elems(int64_t n) {
    return ilist_check_alloc(acton_malloc(n * sizeof($WORD)));
}

static B_ilist ilist_value($WORD *data, int64_t length, void *part) {
    B_ilist il = acton_new(sizeof(struct B_ilist), &B_ilistG_methods,
                           ACTON_GC_KIND(struct B_ilist, B_ilistG_GCFIELDS));
    il->data = data;
    il->length = length;
    il->part = part;
    return il;
}

static bool ilist_is_tree(B_ilist il) {
    return il->data == NULL && il->length > 0;
}

// Nodes ///////////////////////////////////////////////////////////////////////////////////////////

static struct B_ilist_node *ilist_node_alloc(void) {
    return ilist_check_alloc(acton_malloc(sizeof(struct B_ilist_node)));
}

static struct B_ilist_sizes *ilist_sizes_alloc(void) {
    return ilist_check_alloc(acton_malloc_atomic(sizeof(struct B_ilist_sizes)));
}

// The number of children of node, which is at shift and holds size elements
static int ilist_node_count(const struct B_ilist_node *node, int shift, int64_t size) {
    int k = (int)((size - 1) >> shift);
    if (node->sizes != NULL)
        while (node->sizes->total[k] < size)
            k++;
    return k + 1;
}

// The child of node, which is at shift, that holds element i. *i becomes the
// index in the child. No child holds more than 1 << shift elements, so the
// child is not before i >> shift.
static int ilist_node_find(const struct B_ilist_node *node, int shift, int64_t *i) {
    int k = (int)(*i >> shift);
    if (node->sizes == NULL) {
        *i &= ((int64_t)1 << shift) - 1;
        return k;
    }
    const int64_t *total = node->sizes->total;
    while (total[k] <= *i)
        k++;
    if (k > 0)
        *i -= total[k - 1];
    return k;
}

// The number of elements in child k of node, which is at shift and holds size
// elements
static int64_t ilist_child_size(const struct B_ilist_node *node, int shift, int64_t size, int k) {
    if (node->sizes != NULL)
        return node->sizes->total[k] - (k > 0 ? node->sizes->total[k - 1] : 0);
    int64_t rest = size - ((int64_t)k << shift);
    int64_t full = (int64_t)1 << shift;
    return rest < full ? rest : full;
}

// A node at shift of n children of the given sizes
static struct B_ilist_node *ilist_node_new(void **child, const int64_t *size, int n, int shift) {
    struct B_ilist_node *node = ilist_node_alloc();
    memcpy(node->child, child, n * sizeof(void *));
    bool full = true;
    for (int k = 0; k < n - 1; k++)
        full = full && size[k] == (int64_t)1 << shift;
    if (!full) {
        struct B_ilist_sizes *sizes = ilist_sizes_alloc();
        int64_t total = 0;
        for (int k = 0; k < ILIST_WIDTH; k++) {
            total += k < n ? size[k] : 0;
            sizes->total[k] = total;
        }
        node->sizes = sizes;
    }
    return node;
}

// The children of one or two nodes at one shift, on the stack while they
// change
struct ilist_kids {
    int n;
    void *child[2 * ILIST_WIDTH];
    int64_t size[2 * ILIST_WIDTH];
};

static void ilist_kids_push(struct ilist_kids *kids, void *child, int64_t size) {
    kids->child[kids->n] = child;
    kids->size[kids->n++] = size;
}

// Add children from to end - 1 of node, which is at shift and holds size
// elements
static void ilist_kids_push_node(struct ilist_kids *kids, const struct B_ilist_node *node,
                                 int shift, int64_t size, int from, int end) {
    for (int k = from; k < end; k++)
        ilist_kids_push(kids, node->child[k], ilist_child_size(node, shift, size, k));
}

// One child, a leaf or a node at shift - ILIST_BITS, of the given number of
// slots, taken from kids, the children of a node at shift, from slot *slot of
// child *k on. A slot is an element of a leaf or a child of a node, and slots
// holds the number of slots of each child of kids.
static void *ilist_kids_gather(const struct ilist_kids *kids, const int *slots, int shift,
                               int want, int *k, int *slot, int64_t *size) {
    if (*slot == 0 && slots[*k] == want) {
        *size = kids->size[*k];
        return kids->child[(*k)++];
    }
    struct ilist_kids below = {.n = 0};
    $WORD *leaf = shift == ILIST_BITS ? ilist_new_elems(want) : NULL;
    for (int have = 0; have < want;) {
        int left = slots[*k] - *slot;
        int take = left < want - have ? left : want - have;
        if (leaf != NULL)
            memcpy(leaf + have, ($WORD *)kids->child[*k] + *slot, take * sizeof($WORD));
        else
            ilist_kids_push_node(&below, kids->child[*k], shift - ILIST_BITS, kids->size[*k],
                                 *slot, *slot + take);
        have += take;
        *slot += take;
        if (*slot == slots[*k]) {
            *slot = 0;
            (*k)++;
        }
    }
    if (leaf != NULL) {
        *size = want;
        return leaf;
    }
    *size = 0;
    for (int j = 0; j < below.n; j++)
        *size += below.size[j];
    return ilist_node_new(below.child, below.size, below.n, shift - ILIST_BITS);
}

// Move slots between the children of a node at shift, until there are at most
// ILIST_SLACK more children than the fewest that could hold the slots. This
// bounds the search in ilist_node_find.
static void ilist_kids_balance(struct ilist_kids *kids, int shift) {
    int slots[2 * ILIST_WIDTH], want[2 * ILIST_WIDTH];
    int sum = 0;
    for (int k = 0; k < kids->n; k++) {
        if (shift == ILIST_BITS)
            slots[k] = (int)kids->size[k];
        else if (kids->size[k] == (int64_t)1 << shift)
            slots[k] = ILIST_WIDTH;
        else
            slots[k] = ilist_node_count(kids->child[k], shift - ILIST_BITS, kids->size[k]);
        want[k] = slots[k];
        sum += slots[k];
    }
    int most = (sum + ILIST_WIDTH - 1) / ILIST_WIDTH + ILIST_SLACK;
    if (kids->n <= most)
        return;
    int n = kids->n;
    for (int k = 0; n > most; n--) {
        // The first child with room for more than one slot is spread over the
        // children after it
        while (want[k] >= ILIST_WIDTH - 1)
            k++;
        int rest = want[k];
        do {
            int all = rest + want[k + 1];
            want[k] = all < ILIST_WIDTH ? all : ILIST_WIDTH;
            rest = all - want[k];
            k++;
        } while (rest > 0);
        memmove(want + k, want + k + 1, (n - k - 1) * sizeof(int));
        k--;
    }
    struct ilist_kids old = *kids;
    int k = 0, slot = 0;
    kids->n = 0;
    for (int j = 0; j < n; j++) {
        int64_t size;
        void *child = ilist_kids_gather(&old, slots, shift, want[j], &k, &slot, &size);
        ilist_kids_push(kids, child, size);
    }
}

// Trees ///////////////////////////////////////////////////////////////////////////////////////////

// The nodes of a tree without its tail
struct ilist_root {
    struct B_ilist_node *node;
    int shift;
    int64_t size;
};

// One or two nodes at one shift
struct ilist_nodes {
    int n;
    void *node[2];
    int64_t size[2];
};

static struct ilist_nodes ilist_kids_nodes(struct ilist_kids *kids, int shift) {
    struct ilist_nodes res = {.n = 0};
    ilist_kids_balance(kids, shift);
    for (int from = 0; from < kids->n; from += ILIST_WIDTH) {
        int n = kids->n - from < ILIST_WIDTH ? kids->n - from : ILIST_WIDTH;
        res.node[res.n] = ilist_node_new(kids->child + from, kids->size + from, n, shift);
        for (int k = from; k < from + n; k++)
            res.size[res.n] += kids->size[k];
        res.n++;
    }
    return res;
}

// A root for one or two nodes at shift
static struct ilist_root ilist_root_of(struct ilist_nodes nodes, int shift) {
    struct ilist_root r = {nodes.node[0], shift, nodes.size[0]};
    if (nodes.n == 2) {
        r.shift += ILIST_BITS;
        r.node = ilist_node_new(nodes.node, nodes.size, 2, r.shift);
        r.size += nodes.size[1];
    }
    while (r.shift > ILIST_BITS && ilist_node_count(r.node, r.shift, r.size) == 1) {
        r.node = r.node->child[0];
        r.shift -= ILIST_BITS;
    }
    return r;
}

static B_ilist ilist_tree_value(struct ilist_root r, $WORD *tail, int tail_len) {
    struct B_ilist_tree *t = ilist_check_alloc(acton_malloc(sizeof(struct B_ilist_tree)));
    t->root = r.node;
    t->tail = tail;
    t->shift = (uint8_t)r.shift;
    t->tail_len = (uint8_t)tail_len;
    return ilist_value(NULL, r.size + tail_len, t);
}

// Give node, which is at shift, children from child k on that hold the n
// elements at data. The leaves are pointers into data.
static struct B_ilist_node *ilist_carve_node(struct B_ilist_node *node, int k, $WORD *data,
                                             int64_t n, int shift) {
    for (; n > 0; k++) {
        int64_t len = n < (int64_t)1 << shift ? n : (int64_t)1 << shift;
        node->child[k] = shift == ILIST_BITS ? (void *)data
                       : ilist_carve_node(ilist_node_alloc(), 0, data, len, shift - ILIST_BITS);
        data += len;
        n -= len;
    }
    return node;
}

static struct ilist_root ilist_carve($WORD *data, int64_t n) {
    int shift = ILIST_BITS;
    while (n > (int64_t)ILIST_WIDTH << shift)
        shift += ILIST_BITS;
    return (struct ilist_root){ilist_carve_node(ilist_node_alloc(), 0, data, n, shift), shift, n};
}

static struct ilist_root ilist_tree_root(B_ilist il) {
    struct B_ilist_tree *t = il->part;
    return (struct ilist_root){t->root, t->shift, il->length - t->tail_len};
}

// The nodes and the tail of a tree, or of a value of more than ILIST_WIDTH
// elements in one array, whose leaves then lie in that array
static struct ilist_root ilist_split(B_ilist il, $WORD **tail, int *tail_len) {
    if (il->data == NULL) {
        struct B_ilist_tree *t = il->part;
        *tail = t->tail;
        *tail_len = t->tail_len;
        return ilist_tree_root(il);
    }
    *tail_len = (int)((il->length - 1) % ILIST_WIDTH) + 1;
    *tail = il->data + il->length - *tail_len;
    return ilist_carve(il->data, il->length - *tail_len);
}

// A chain of nodes up to shift that holds only leaf
static void *ilist_chain($WORD *leaf, int shift) {
    void *child = leaf;
    for (int s = ILIST_BITS; s <= shift; s += ILIST_BITS) {
        struct B_ilist_node *above = ilist_node_alloc();
        above->child[0] = child;
        child = above;
    }
    return child;
}

// node, which is at shift and holds size elements, with leaf after its last
// element, or NULL if its last node at some shift has no room
static struct B_ilist_node *ilist_node_push(const struct B_ilist_node *node, int shift,
                                            int64_t size, $WORD *leaf, int len) {
    int k = ilist_node_count(node, shift, size) - 1;
    void *child = NULL;
    if (shift > ILIST_BITS)
        child = ilist_node_push(node->child[k], shift - ILIST_BITS,
                                ilist_child_size(node, shift, size, k), leaf, len);
    bool full = true;
    if (child == NULL) {
        if (++k == ILIST_WIDTH)
            return NULL;
        full = size == (int64_t)k << shift;
        child = ilist_chain(leaf, shift - ILIST_BITS);
    }
    struct B_ilist_node *res = ilist_node_alloc();
    memcpy(res->child, node->child, k * sizeof(void *));
    res->child[k] = child;
    if (node->sizes != NULL || !full) {
        struct B_ilist_sizes *sizes = ilist_sizes_alloc();
        for (int j = 0; j < k; j++)
            sizes->total[j] = node->sizes != NULL ? node->sizes->total[j]
                            : j < k - 1 ? (int64_t)(j + 1) << shift : size;
        for (int j = k; j < ILIST_WIDTH; j++)
            sizes->total[j] = size + len;
        res->sizes = sizes;
    }
    return res;
}

static struct ilist_root ilist_root_push(struct ilist_root r, $WORD *leaf, int len) {
    struct B_ilist_node *node = ilist_node_push(r.node, r.shift, r.size, leaf, len);
    if (node == NULL) {
        void *child[] = {r.node, ilist_chain(leaf, r.shift)};
        int64_t size[] = {r.size, len};
        r.shift += ILIST_BITS;
        node = ilist_node_new(child, size, 2, r.shift);
    }
    r.node = node;
    r.size += len;
    return r;
}

// node, which is at shift and holds size elements, and after them the n
// elements at data, for which it has room. The first of them fill up the last
// leaf of node, so that the other leaves can be pointers into data and no node
// needs sizes. NULL if a node on the right edge of node has sizes. If none has,
// the other nodes are full and have none either.
static struct B_ilist_node *ilist_node_fill(const struct B_ilist_node *node, int shift,
                                            int64_t size, $WORD *data, int64_t n) {
    if (node->sizes != NULL)
        return NULL;
    int k = ilist_node_count(node, shift, size) - 1;
    int64_t have = size - ((int64_t)k << shift);
    int64_t room = ((int64_t)1 << shift) - have;
    int64_t fill = n < room ? n : room;
    void *last = node->child[k];
    if (fill > 0 && shift == ILIST_BITS) {
        $WORD *leaf = ilist_new_elems(have + fill);
        memcpy(leaf, last, have * sizeof($WORD));
        memcpy(leaf + have, data, fill * sizeof($WORD));
        last = leaf;
    } else if (fill > 0) {
        last = ilist_node_fill(last, shift - ILIST_BITS, have, data, fill);
        if (last == NULL)
            return NULL;
    }
    struct B_ilist_node *res = ilist_node_alloc();
    memcpy(res->child, node->child, k * sizeof(void *));
    res->child[k] = last;
    return ilist_carve_node(res, k + 1, data + fill, n - fill, shift);
}

// The same for a root, which gets nodes above it where it has no room
static struct ilist_root ilist_root_fill(struct ilist_root r, $WORD *data, int64_t n) {
    while (r.size + n > (int64_t)ILIST_WIDTH << r.shift) {
        struct B_ilist_node *above = ilist_node_alloc();
        above->child[0] = r.node;
        r.node = above;
        r.shift += ILIST_BITS;
    }
    r.node = ilist_node_fill(r.node, r.shift, r.size, data, n);
    r.size += n;
    return r;
}

// The elements of r, the tail and then v[0..n), n >= 1, which with the tail
// are at most 2 * ILIST_WIDTH
static B_ilist ilist_extend(struct ilist_root r, $WORD *tail, int tail_len, $WORD const *v, int n) {
    if (tail_len + n > ILIST_WIDTH) {
        int fill = ILIST_WIDTH - tail_len;
        $WORD *leaf = tail;
        if (fill > 0) {
            leaf = ilist_new_elems(ILIST_WIDTH);
            memcpy(leaf, tail, tail_len * sizeof($WORD));
            memcpy(leaf + tail_len, v, fill * sizeof($WORD));
        }
        r = ilist_root_push(r, leaf, ILIST_WIDTH);
        v += fill;
        n -= fill;
        tail_len = 0;
    }
    $WORD *end = ilist_new_elems(tail_len + n);
    memcpy(end, tail, tail_len * sizeof($WORD));
    memcpy(end + tail_len, v, n * sizeof($WORD));
    return ilist_tree_value(r, end, tail_len + n);
}

// Reads ///////////////////////////////////////////////////////////////////////////////////////////

$WORD *B_ilist_run(B_ilist il, int64_t i, int64_t *start, int64_t *n) {
    if (il->data != NULL) {
        *start = 0;
        *n = il->length;
        return il->data;
    }
    struct B_ilist_tree *t = il->part;
    int64_t size = il->length - t->tail_len;
    if (i >= size) {
        *start = size;
        *n = t->tail_len;
        return t->tail;
    }
    struct B_ilist_node *node = t->root;
    int64_t at = i;
    for (int shift = t->shift;; shift -= ILIST_BITS) {
        int k = ilist_node_find(node, shift, &at);
        size = ilist_child_size(node, shift, size, k);
        if (shift == ILIST_BITS) {
            *start = i - at;
            *n = size;
            return node->child[k];
        }
        node = node->child[k];
    }
}

static $WORD ilist_tree_get(B_ilist il, int64_t i) {
    struct B_ilist_tree *t = il->part;
    int64_t size = il->length - t->tail_len;
    if (i >= size)
        return t->tail[i - size];
    struct B_ilist_node *node = t->root;
    for (int shift = t->shift; shift > ILIST_BITS; shift -= ILIST_BITS)
        node = node->child[ilist_node_find(node, shift, &i)];
    $WORD *leaf = node->child[ilist_node_find(node, ILIST_BITS, &i)];
    return leaf[i];
}

$WORD B_ilist_getitem(B_ilist il, int64_t n) {
    int64_t len = il->length;
    int64_t ix0 = n < 0 ? len + n : n;
    if (ix0 < 0 || ix0 >= len)
        B_IndexError_raise(ix0, (B_str)&list_getitem_msg);
    if (il->data != NULL)
        return il->data[ix0];
    return ilist_tree_get(il, ix0);
}

// Reads of elements that lie near each other: the run that holds the element
// read last, which ends before index end
struct ilist_reader {
    B_ilist il;
    $WORD *run;
    int64_t start;
    int64_t end;
};

// Element i of the ilist of r, 0 <= i < length
static inline $WORD ilist_read(struct ilist_reader *r, int64_t i) {
    if (i < r->start || i >= r->end) {
        int64_t n;
        r->run = B_ilist_run(r->il, i, &r->start, &n);
        r->end = r->start + n;
    }
    return r->run[i - r->start];
}

// Copy n elements of il from index i on
static void ilist_copy_elems($WORD *to, B_ilist il, int64_t i, int64_t n) {
    while (n > 0) {
        int64_t start, len;
        $WORD *run = B_ilist_run(il, i, &start, &len);
        int64_t take = start + len - i < n ? start + len - i : n;
        memcpy(to, run + (i - start), take * sizeof($WORD));
        to += take;
        i += take;
        n -= take;
    }
}

// n elements of il from index i on, as a flat value of its own
static B_ilist ilist_copy(B_ilist il, int64_t i, int64_t n) {
    if (n == 0)
        return &ilist_empty;
    $WORD *data = ilist_new_elems(n);
    ilist_copy_elems(data, il, i, n);
    return ilist_value(data, n, NULL);
}

B_ilist B_ilist_contiguous(B_ilist il) {
    return ilist_is_tree(il) ? ilist_copy(il, 0, il->length) : il;
}

// Slices //////////////////////////////////////////////////////////////////////////////////////////

// The first end elements of node, 1 <= end <= size
static struct B_ilist_node *ilist_cut_right(struct B_ilist_node *node, int shift, int64_t size,
                                            int64_t end) {
    if (end == size)
        return node;
    int64_t last = end - 1;
    int k = ilist_node_find(node, shift, &last);
    struct ilist_kids kids = {.n = 0};
    ilist_kids_push_node(&kids, node, shift, size, 0, k + 1);
    if (shift > ILIST_BITS)
        kids.child[k] = ilist_cut_right(kids.child[k], shift - ILIST_BITS, kids.size[k], last + 1);
    kids.size[k] = last + 1;
    return ilist_node_new(kids.child, kids.size, kids.n, shift);
}

// The elements of node from start on, 0 <= start < size
static struct B_ilist_node *ilist_cut_left(struct B_ilist_node *node, int shift, int64_t size,
                                           int64_t start) {
    if (start == 0)
        return node;
    int k = ilist_node_find(node, shift, &start);
    struct ilist_kids kids = {.n = 0};
    ilist_kids_push_node(&kids, node, shift, size, k, ilist_node_count(node, shift, size));
    if (shift == ILIST_BITS)
        kids.child[0] = ($WORD *)kids.child[0] + start;
    else
        kids.child[0] = ilist_cut_left(kids.child[0], shift - ILIST_BITS, kids.size[0], start);
    kids.size[0] -= start;
    return ilist_node_new(kids.child, kids.size, kids.n, shift);
}

// Elements start to stop - 1 of il, 0 <= start <= stop <= length
static B_ilist ilist_slice(B_ilist il, int64_t start, int64_t stop) {
    int64_t n = stop - start;
    if (n == il->length)
        return il;
    if (n <= ILIST_COPY_LIMIT)
        return ilist_copy(il, start, n);
    if (il->data != NULL)
        return ilist_value(il->data + start, n, il->part != NULL ? il->part : il->data);
    // The run that holds the last element gives the tail. It starts after
    // start, since the slice is longer than a run.
    int64_t from, len;
    $WORD *tail = B_ilist_run(il, stop - 1, &from, &len);
    struct ilist_root r = ilist_tree_root(il);
    struct B_ilist_node *node = ilist_cut_right(r.node, r.shift, r.size, from);
    struct ilist_nodes one = {1, {ilist_cut_left(node, r.shift, from, start)}, {from - start}};
    return ilist_tree_value(ilist_root_of(one, r.shift), tail, (int)(stop - from));
}

B_ilist B_ilist_getslice(B_ilist il, B_slice slc) {
    int64_t start, stop, step, slen;
    normalize_slice(slc, il->length, &slen, &start, &stop, &step);
    if (slen == 0)
        return &ilist_empty;
    if (step == 1)
        return ilist_slice(il, start, start + slen);
    $WORD *data = ilist_new_elems(slen);
    struct ilist_reader r = {.il = il};
    for (int64_t i = 0; i < slen; i++)
        data[i] = ilist_read(&r, start + i * step);
    return ilist_value(data, slen, NULL);
}

// Concatenation ///////////////////////////////////////////////////////////////////////////////////

// The elements of l and then those of r. Only the nodes on the right edge of
// l and on the left edge of r change.
static struct ilist_nodes ilist_join(struct ilist_root l, struct ilist_root r) {
    int shift = l.shift > r.shift ? l.shift : r.shift;
    // The last child of l and the first of r, or all of the lower one
    struct ilist_root last = l, first = r;
    int nl = 0, nr = 0;
    if (l.shift == shift) {
        nl = ilist_node_count(l.node, shift, l.size);
        last = (struct ilist_root){l.node->child[nl - 1], shift - ILIST_BITS,
                                   ilist_child_size(l.node, shift, l.size, nl - 1)};
    }
    if (r.shift == shift) {
        nr = ilist_node_count(r.node, shift, r.size);
        first = (struct ilist_root){r.node->child[0], shift - ILIST_BITS,
                                    ilist_child_size(r.node, shift, r.size, 0)};
    }
    struct ilist_kids kids = {.n = 0};
    if (nl > 0)
        ilist_kids_push_node(&kids, l.node, shift, l.size, 0, nl - 1);
    if (shift > ILIST_BITS) {
        struct ilist_nodes mid = ilist_join(last, first);
        for (int k = 0; k < mid.n; k++)
            ilist_kids_push(&kids, mid.node[k], mid.size[k]);
    } else if (last.size + first.size <= ILIST_WIDTH) {
        // Two leaves that fit in one become one. So the parts of a tree with
        // full leaves, put back around a replaced element, have full leaves.
        int64_t n = last.size + first.size;
        $WORD *leaf = ilist_new_elems(n);
        memcpy(leaf, last.node, last.size * sizeof($WORD));
        memcpy(leaf + last.size, first.node, first.size * sizeof($WORD));
        ilist_kids_push(&kids, leaf, n);
    } else {
        ilist_kids_push(&kids, last.node, last.size);
        ilist_kids_push(&kids, first.node, first.size);
    }
    if (nr > 0)
        ilist_kids_push_node(&kids, r.node, shift, r.size, 1, nr);
    return ilist_kids_nodes(&kids, shift);
}

B_ilist B_ilist_add(B_ilist a, B_ilist b) {
    if (a->length == 0)
        return b;
    if (b->length == 0)
        return a;
    int64_t n = a->length + b->length;
    check_list_len(n);
    if (n <= ILIST_ADD_COPY_LIMIT) {
        $WORD *data = ilist_new_elems(n);
        ilist_copy_elems(data, a, 0, a->length);
        ilist_copy_elems(data + a->length, b, 0, b->length);
        return ilist_value(data, n, NULL);
    }
    struct ilist_root l;
    $WORD *tail;
    int tail_len;
    if (a->data != NULL && a->length <= ILIST_WIDTH) {
        l = ilist_carve(a->data, a->length);
    } else {
        l = ilist_split(a, &tail, &tail_len);
        if (b->data != NULL && tail_len + b->length <= 2 * ILIST_WIDTH)
            return ilist_extend(l, tail, tail_len, b->data, (int)b->length);
        l = ilist_root_push(l, tail, tail_len);
    }
    struct ilist_root r;
    if (b->data != NULL) {
        // b has more than ILIST_WIDTH elements here
        tail_len = (int)((n - 1) % ILIST_WIDTH) + 1;
        r = ilist_root_fill(l, b->data, b->length - tail_len);
        if (r.node != NULL)
            return ilist_tree_value(r, b->data + b->length - tail_len, tail_len);
    }
    r = ilist_split(b, &tail, &tail_len);
    int shift = l.shift > r.shift ? l.shift : r.shift;
    return ilist_tree_value(ilist_root_of(ilist_join(l, r), shift), tail, tail_len);
}

B_ilist B_ilist_mul(B_ilist il, int64_t count) {
    int64_t len = il->length;
    if (len == 0 || count <= 0)
        return &ilist_empty;
    if (count == 1)
        return il;
    // The count times the length could overflow, so the count is checked
    // against how many copies fit instead
    if (count > MAX_LIST_LEN / len)
        RAISE_EXC(&B_list_too_long_error);
    $WORD *data = ilist_new_elems(len * count);
    ilist_copy_elems(data, il, 0, len);
    for (int64_t i = 1; i < count; i++)
        memcpy(data + i * len, data, len * sizeof($WORD));
    return ilist_value(data, len * count, NULL);
}

B_ilist B_ilist_zero(void) {
    return &ilist_empty;
}

// Comparisons and formatting //////////////////////////////////////////////////////////////////////

static bool ilist_eq(B_ilist a, B_ilist b, B_Eq eqwit) {
    if (a == b)
        return true;
    if (a->length != b->length)
        return false;
    struct ilist_reader ra = {.il = a}, rb = {.il = b};
    for (int64_t i = 0; i < a->length; i++) {
        if (eqwit->$class->__ne__(eqwit, ilist_read(&ra, i), ilist_read(&rb, i)))
            return false;
    }
    return true;
}

static bool ilist_lt(B_ilist a, B_ilist b, B_Ord ordwit) {
    struct ilist_reader ra = {.il = a}, rb = {.il = b};
    int64_t minlen = a->length < b->length ? a->length : b->length;
    int64_t i = 0;
    while (i < minlen && ordwit->$class->__eq__(ordwit, ilist_read(&ra, i), ilist_read(&rb, i)))
        i++;
    if (i == a->length)
        return i < b->length;
    if (i == b->length)
        return false;
    return ordwit->$class->__lt__(ordwit, ilist_read(&ra, i), ilist_read(&rb, i));
}

static bool ilist_contains(B_ilist il, B_Eq eqwit, $WORD elem) {
    struct ilist_reader r = {.il = il};
    for (int64_t i = 0; i < il->length; i++) {
        if (eqwit->$class->__eq__(eqwit, elem, ilist_read(&r, i)))
            return true;
    }
    return false;
}

bool B_ilist_bool(B_ilist self) {
    return self->length > 0;
}

B_str B_ilist_str(B_ilist self, B_Show elements) {
    B_str contents = B_list_base_str((B_list_base)B_ilist_contiguous(self), elements);
    return $FORMAT_len("ilist(%s)", 9, contents);
}

// Construction, freeze and serialization //////////////////////////////////////////////////////////

// The list becomes the ilist. A list that is used after this has no capacity,
// so an append gives it another array.
static B_ilist ilist_freeze(B_list lst) {
    B_ilist frozen = (B_ilist)lst;
    frozen->part = NULL;
    frozen->$class = &B_ilistG_methods;
    return frozen;
}

B_ilist B_FreezeD_listD_freeze(B_FreezeD_list wit, B_list self) {
    return ilist_freeze(self);
}

// A flat ilist of the elements of iterable: iterable itself if it is one
B_ilist B_ilistG_new(B_Iterable wit, $WORD iterable) {
    if (!iterable || !wit)
        return &ilist_empty;
    if (wit == (B_Iterable)B_CollectionD_ISequenceD_ilistG_witness) {
        B_ilist il = iterable;
        return il->data != NULL && il->part == NULL ? il : ilist_copy(il, 0, il->length);
    }
    if (wit == (B_Iterable)B_CollectionD_SequenceD_listG_witness) {
        B_list lst = iterable;
        if (lst->length == 0)
            return &ilist_empty;
        $WORD *data = ilist_new_elems(lst->length);
        memcpy(data, lst->data, lst->length * sizeof($WORD));
        return ilist_value(data, lst->length, NULL);
    }
    return ilist_freeze(B_listG_new(wit, iterable));
}

B_NoneType B_ilistD___init__(B_ilist self, B_Iterable wit, $WORD iterable) {
    B_ilist il = B_ilistG_new(wit, iterable);
    self->data = il->data;
    self->length = il->length;
    self->part = il->part;
    return B_None;
}

// ILIST_ID is above ITEM_ID, so $step_serialize has emitted the header row and
// $step_deserialize has read it. The next row holds the length, and the rows
// of the elements follow.
void B_ilistD___serialize__(B_ilist self, $Serial$state state) {
    int64_t len = self->length;
    $val_serialize(ILIST_ID, &len, state);
    struct ilist_reader r = {.il = self};
    for (int64_t i = 0; i < len; i++)
        $step_serialize(ilist_read(&r, i), state);
}

// Every form is restored flat
B_ilist B_ilistD___deserialize__(B_ilist self, $Serial$state state) {
    if (!self)
        self = $DNEW(B_ilist, state);
    int64_t len = (int64_t)$val_deserialize(state);
    check_list_len(len);
    $WORD *data = len > 0 ? ilist_new_elems(len) : NULL;
    self->length = len;
    self->part = NULL;
    // The elements may lead back to self, so it gets the array before them
    ACTON_STORE(self, self->data, data);
    for (int64_t i = 0; i < len; i++)
        data[i] = $step_deserialize(state);
    return self;
}

// Iterators ///////////////////////////////////////////////////////////////////////////////////////

// Whether src has an element at index nxt, and if so, the run that holds it
// set in run_end and base
static bool ilist_iter_run(B_IteratorD_ilist self, int64_t nxt) {
    if (nxt >= self->src->length)
        return false;
    int64_t start, n;
    $WORD *run = B_ilist_run(self->src, nxt, &start, &n);
    self->run_end = start + n;
    self->base = (uintptr_t)run - (uintptr_t)start * sizeof($WORD);
    return true;
}

static bool B_IteratorD_ilistD_next(B_IteratorD_ilist self, $WORD *out) {
    int64_t nxt = self->nxt;
    if (nxt >= self->run_end && !ilist_iter_run(self, nxt))
        return false;
    self->nxt = nxt + 1;
    *out = *($WORD *)(self->base + (uintptr_t)nxt * sizeof($WORD));
    return true;
}

static void B_IteratorD_ilistD_init(B_IteratorD_ilist self, B_ilist src) {
    self->src = src;
    self->nxt = 0;
    self->run_end = 0;
    self->base = 0;
}

B_Iterator B_ilist_iter_init(B_IteratorD_ilist iter, B_ilist src) {
    iter->$class = &B_IteratorD_ilistG_methods;
    B_IteratorD_ilistD_init(iter, src);
    return (B_Iterator)iter;
}

B_Iterator B_ilist_iter(B_ilist il) {
    B_IteratorD_ilist iter = acton_new(sizeof(struct B_IteratorD_ilist), &B_IteratorD_ilistG_methods,
                                       ACTON_GC_KIND(struct B_IteratorD_ilist, B_IteratorD_ilistG_GCFIELDS));
    return B_ilist_iter_init(iter, il);
}

B_Iterator B_ilist_reversed(B_ilist il) {
    int64_t len = il->length;
    if (len == 0)
        return B_ilist_iter(il);
    $WORD *data = ilist_new_elems(len);
    struct ilist_reader r = {.il = il};
    for (int64_t i = 0; i < len; i++)
        data[i] = ilist_read(&r, len - 1 - i);
    return B_ilist_iter(ilist_value(data, len, NULL));
}

static void B_IteratorD_ilistD_serialize(B_IteratorD_ilist self, $Serial$state state) {
    $step_serialize(self->src, state);
    $step_serialize(toB_int(self->nxt), state);
}

static B_IteratorD_ilist B_IteratorD_ilistD_deserialize(B_IteratorD_ilist self, $Serial$state state) {
    if (!self)
        self = $DNEW(B_IteratorD_ilist, state);
    ACTON_STORE(self, self->src, (B_ilist)$step_deserialize(state));
    self->nxt = fromB_int((B_int)$step_deserialize(state));
    self->run_end = 0;
    self->base = 0;
    return self;
}

struct B_IteratorD_ilistG_class B_IteratorD_ilistG_methods = {
    "B_IteratorD_ilist", 0, UNASSIGNED, ($SuperG_class)&B_IteratorG_methods,
    B_IteratorD_ilistD_init, B_IteratorD_ilistD_serialize, B_IteratorD_ilistD_deserialize,
    B_IteratorD_ilistD_next
};

// ISequence[ilist] wrappers ///////////////////////////////////////////////////////////////////////

$WORD B_ISequenceD_ilistD___getitem__(B_ISequenceD_ilist wit, B_ilist lst, B_int n) {
    return B_ilist_getitem(lst, n->val);
}

B_ilist B_ISequenceD_ilistD___getslice__(B_ISequenceD_ilist wit, B_ilist lst, B_slice slc) {
    return B_ilist_getslice(lst, slc);
}

B_Iterator B_ISequenceD_ilistD___reversed__(B_ISequenceD_ilist wit, B_ilist lst) {
    return B_ilist_reversed(lst);
}

B_Iterator B_CollectionD_ISequenceD_ilistD___iter__(B_CollectionD_ISequenceD_ilist wit, B_ilist lst) {
    return B_ilist_iter(lst);
}

B_ilist B_CollectionD_ISequenceD_ilistD___fromiter__(B_CollectionD_ISequenceD_ilist wit,
                                                      B_Iterable iterwit, $WORD iter) {
    return B_ilistG_new(iterwit, iter);
}

int64_t B_CollectionD_ISequenceD_ilistD___len__(B_CollectionD_ISequenceD_ilist wit, B_ilist lst) {
    return lst->length;
}

B_ilist B_TimesD_ISequenceD_ilistD___add__(B_TimesD_ISequenceD_ilist wit, B_ilist lst, B_ilist other) {
    return B_ilist_add(lst, other);
}

B_ilist B_TimesD_ISequenceD_ilistD___zero__(B_TimesD_ISequenceD_ilist wit) {
    return &ilist_empty;
}

B_ilist B_TimesD_ISequenceD_ilistD___mul__(B_TimesD_ISequenceD_ilist wit, B_ilist lst, B_int n) {
    return B_ilist_mul(lst, n->val);
}

bool B_ContainerD_ilistD___contains__(B_ContainerD_ilist wit, B_ilist lst, $WORD elem) {
    return ilist_contains(lst, wit->W_EqD_AD_ContainerD_ilist, elem);
}

bool B_ContainerD_ilistD___containsnot__(B_ContainerD_ilist wit, B_ilist lst, $WORD elem) {
    return !ilist_contains(lst, wit->W_EqD_AD_ContainerD_ilist, elem);
}

bool B_EqD_ilistD___eq__(B_EqD_ilist wit, B_ilist a, B_ilist b) {
    return ilist_eq(a, b, wit->W_EqD_AD_EqD_ilist);
}

bool B_OrdD_ilistD___lt__(B_OrdD_ilist wit, B_ilist a, B_ilist b) {
    return ilist_lt(a, b, wit->W_OrdD_AD_OrdD_ilist);
}

B_DEFINE_BOOL(ilist)

B_str B_ShowD_ilistD___str__(B_ShowD_ilist witness, B_ilist self) {
    return B_ilist_str(self, witness->W_ShowD_AD_ShowD_ilist);
}

B_str B_ShowD_ilistD___repr__(B_ShowD_ilist witness, B_ilist self) {
    return B_ilist_str(self, witness->W_ShowD_AD_ShowD_ilist);
}
