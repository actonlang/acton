#include <stdio.h>
#include <gc.h>

void ilist_formsQ___ext_init__() {}

int64_t ilist_formsQ_form(B_ilist il) {
    if (il->data == NULL && il->length > 0)
        return 2;
    return il->part != NULL ? 1 : 0;
}

bool ilist_formsQ_same(B_ilist a, B_ilist b) {
    return a == b;
}

B_NoneType ilist_formsQ_collect() {
    GC_gcollect();
    return B_None;
}

B_Iterator ilist_formsQ_restore_iterator(B_bytes data) {
    return (B_Iterator)B_deserialize(data);
}

static const char *broken;
static int64_t with_sizes;
static int64_t steps;

#define RULE(condition) do { if (!(condition) && broken == NULL) broken = #condition; } while (0)

// The number of elements of node, which is at shift and should hold size
static int64_t check_node(struct B_ilist_node *node, int shift, int64_t size) {
    int64_t sum = 0;
    int n = 0;
    while (n < ILIST_WIDTH && node->child[n] != NULL)
        n++;
    RULE(n > 0);
    for (int k = n; k < ILIST_WIDTH; k++)
        RULE(node->child[k] == NULL);
    if (node->sizes != NULL)
        with_sizes++;
    for (int k = 0; k < n; k++) {
        int64_t child;
        if (node->sizes != NULL)
            child = node->sizes->total[k] - (k > 0 ? node->sizes->total[k - 1] : 0);
        else
            child = k < n - 1 ? (int64_t)1 << shift : size - sum;
        RULE(child > 0 && child <= (int64_t)1 << shift);
        if (broken != NULL)
            return 0;
        // A lookup starts at child sum >> shift
        if (k - (sum >> shift) > steps)
            steps = k - (sum >> shift);
        if (shift > ILIST_BITS)
            RULE(check_node(node->child[k], shift - ILIST_BITS, child) == child);
        sum += child;
    }
    if (node->sizes != NULL)
        for (int k = n; k < ILIST_WIDTH; k++)
            RULE(node->sizes->total[k] == size);
    return sum;
}

static void check(B_ilist il) {
    broken = NULL;
    with_sizes = 0;
    steps = 0;
    if (ilist_formsQ_form(il) != 2)
        return;
    struct B_ilist_tree *t = il->part;
    RULE(il->length > ILIST_COPY_LIMIT);
    RULE(t->tail != NULL && t->tail_len >= 1 && t->tail_len <= ILIST_WIDTH);
    RULE(t->shift >= ILIST_BITS && t->shift % ILIST_BITS == 0);
    int64_t size = il->length - t->tail_len;
    RULE(size > 0);
    if (broken == NULL)
        RULE(check_node(t->root, t->shift, size) == size);
    RULE(t->shift == ILIST_BITS || t->root->child[1] != NULL);
}

B_str ilist_formsQ_broken_rule(B_ilist il) {
    check(il);
    return actStrFromCStringCopy(broken != NULL ? broken : "");
}

int64_t ilist_formsQ_nodes_with_sizes(B_ilist il) {
    check(il);
    return with_sizes;
}

int64_t ilist_formsQ_most_steps(B_ilist il) {
    check(il);
    return steps;
}
