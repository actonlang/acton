#include <string.h>
#include <gc/gc_mark.h>

void str_nodesQ___ext_init__() {
}

#define CHECK(condition) do { \
    if (!(condition)) \
        $RAISE((B_BaseException)B_ValueErrorG_new(actStrFromCString(#condition))); \
} while (0)

static int64_t str_depth(B_str s) {
    return s->bytes != NULL ? 0 : ((B_strN)s)->depth;
}

static int64_t bytes_depth(B_bytes b) {
    return b->bytes != NULL ? 0 : ((B_bytesN)b)->depth;
}

// Whether d is a bitmap descriptor that names the words at byte offsets a
// and b and no other
static bool names_words(GC_word d, size_t a, size_t b) {
    GC_word words = ((GC_word)1 << (63 - a / sizeof(GC_word))) | ((GC_word)1 << (63 - b / sizeof(GC_word)));
    return (d & GC_DS_TAGS) == GC_DS_BITMAP && (d & ~(GC_word)GC_DS_TAGS) == words;
}

// Whether the leaves of s that the chunk cursor gives are want, in nleaves
// runs
static bool str_chunks_are(B_str s, const char *want, int64_t nleaves) {
    act_chunks it;
    actStrChunks(&it, s);
    const unsigned char *p;
    int64_t n;
    int64_t pos = 0;
    int64_t leaves = 0;
    while (actChunkNext(&it, &p, &n)) {
        if (pos + n > s->nbytes || memcmp(p, want + pos, n) != 0)
            return false;
        pos += n;
        leaves++;
    }
    return pos == s->nbytes && leaves == nleaves;
}

static bool bytes_chunks_are(B_bytes b, const char *want, int64_t nleaves) {
    act_chunks it;
    actBytesChunks(&it, b);
    const unsigned char *p;
    int64_t n;
    int64_t pos = 0;
    int64_t leaves = 0;
    while (actChunkNext(&it, &p, &n)) {
        if (pos + n > b->nbytes || memcmp(p, want + pos, n) != 0)
            return false;
        pos += n;
        leaves++;
    }
    return pos == b->nbytes && leaves == nleaves;
}

// Whether actStrToCString raises nul_error for s
static bool to_cstring_raises(B_str s, B_ValueError nul_error) {
    bool raised = false;
    struct JumpBuf frame;
    if ($PUSH(&frame)) {
        actStrToCString(s, nul_error);
        $DROP();
    } else {
        B_BaseException ex = $POP();
        raised = ex == (B_BaseException)nul_error;
    }
    return raised;
}

bool str_nodesQ_check_str_nodes() {
    const char *want = "h\xc3\xa9llo, w\xc3\xb6rld!";
    int64_t n = (int64_t)strlen(want);
    B_str a = actStrFromCStringCopy("h\xc3\xa9llo, ");
    B_str b = actStrFromCStringCopy("w\xc3\xb6rld");
    B_str c = actStrFromCStringCopy("!");
    B_str left_deep = str_node(str_node(a, b), c);
    B_str right_deep = str_node(a, str_node(b, c));
    B_str split = str_node(actStrFromCStringCopy("h\xc3\xa9"), actStrFromCStringCopy("llo, w\xc3\xb6rld!"));
    CHECK(left_deep->bytes == NULL && left_deep->nbytes == n && left_deep->nchars == 13);
    CHECK(str_depth(left_deep) == 2 && str_depth(split) == 1);

    unsigned char buf[64];
    memset(buf, 0, sizeof(buf));
    actStrCopyTo(buf, left_deep);
    CHECK(memcmp(buf, want, n) == 0 && buf[n] == 0);
    memset(buf, 0, sizeof(buf));
    actStrCopyTo(buf, right_deep);
    CHECK(memcmp(buf, want, n) == 0 && buf[n] == 0);
    actStrCopyTo(buf, a);
    CHECK(memcmp(buf, a->bytes, a->nbytes) == 0);

    CHECK(str_chunks_are(left_deep, want, 3));
    CHECK(str_chunks_are(right_deep, want, 3));
    CHECK(str_chunks_are(split, want, 2));
    CHECK(str_chunks_are(a, (const char *)a->bytes, 1));

    unsigned char *copy = NULL;
    const unsigned char *r = actStrRead(a, &copy);
    CHECK(r == a->bytes && copy == NULL);
    r = actStrRead(right_deep, &copy);
    CHECK(copy != NULL && r == copy && memcmp(r, want, n) == 0);
    free(copy);

    B_str flat = actStrFlat(left_deep);
    CHECK(flat->bytes != NULL && flat->nbytes == n && flat->nchars == 13);
    CHECK(memcmp(flat->bytes, want, n) == 0);
    CHECK(actStrFlat(a) == a);

    CHECK(B_str_eq(left_deep, right_deep) && B_str_eq(left_deep, flat));
    CHECK(B_str_eq(split, left_deep) && B_str_eq(right_deep, split) && B_str_eq(flat, split));
    B_str other = str_node(a, actStrFromCStringCopy("w\xc3\xb6rld?"));
    CHECK(other->nbytes == n && !B_str_eq(left_deep, other) && !B_str_eq(other, flat));
    CHECK(!B_str_eq(left_deep, a));
    CHECK(B_str_eq_lit(left_deep, want, n) && B_str_eq_lit(split, want, n));
    CHECK(!B_str_eq_lit(left_deep, want, n - 1) && !B_str_eq_lit(other, want, n));

    B_Hashable wit = (B_Hashable)B_HashableD_strG_witness;
    CHECK(B_hash(wit, left_deep) == B_hash(wit, flat));
    CHECK(B_hash(wit, split) == B_hash(wit, flat) && B_hash(wit, right_deep) == B_hash(wit, flat));
    CHECK(B_hash(wit, other) != B_hash(wit, flat));

    B_ValueError nul_error = B_ValueErrorG_new(actStrFromCString("NUL"));
    const char *cs = actStrToCString(split, nul_error);
    CHECK((int64_t)strlen(cs) == n && memcmp(cs, want, n) == 0);
    CHECK(to_cstring_raises(str_node(a, actStrFromCStringLengthCopy("x\0y", 3)), nul_error));
    CHECK(!to_cstring_raises(left_deep, nul_error));

    // Chains of nodes 90 deep, one leaning left and one leaning right
    B_str x = actStrFromCStringCopy("x");
    B_str y = actStrFromCStringCopy("y");
    B_str deep_left = x;
    B_str deep_right = x;
    char left_want[91];
    char right_want[91];
    left_want[0] = 'x';
    right_want[90] = 'x';
    for (int i = 0; i < 90; i++) {
        deep_left = str_node(deep_left, y);
        deep_right = str_node(y, deep_right);
        left_want[i + 1] = 'y';
        right_want[i] = 'y';
    }
    CHECK(str_depth(deep_left) == 90 && deep_left->nbytes == 91 && deep_left->nchars == 91);
    CHECK(str_depth(deep_right) == 90 && deep_right->nbytes == 91);
    CHECK(str_chunks_are(deep_left, left_want, 91));
    CHECK(str_chunks_are(deep_right, right_want, 91));
    B_str deep_flat = actStrFlat(deep_left);
    CHECK(deep_flat->nbytes == 91 && memcmp(deep_flat->bytes, left_want, 91) == 0);
    CHECK(B_str_eq(deep_left, deep_flat) && B_str_eq_lit(deep_left, left_want, 91));
    CHECK(B_str_eq_lit(deep_right, right_want, 91) && !B_str_eq(deep_right, deep_left));
    CHECK(B_hash(wit, deep_left) == B_hash(wit, deep_flat));

    // A node is of the class kind, which the collector marks by the
    // descriptor of str: left and right, and not bytes
    CHECK(GC_get_kind_and_size(left_deep, NULL) == ACTON_GC_CLASS_KIND);
    CHECK(names_words(B_strG_methods.$GCdescr, offsetof(struct B_strN, left), offsetof(struct B_strN, right)));
    return true;
}

bool str_nodesQ_check_bytes_nodes() {
    const char want[] = "ab\0cd\xff" "efgh";
    int64_t n = (int64_t)sizeof(want) - 1;
    B_bytes a = actBytesFromCStringLengthCopy("ab\0", 3);
    B_bytes b = actBytesFromCStringLengthCopy("cd\xff", 3);
    B_bytes c = actBytesFromCStringLengthCopy("efgh", 4);
    B_bytes left_deep = bytes_node(bytes_node(a, b), c);
    B_bytes right_deep = bytes_node(a, bytes_node(b, c));
    CHECK(left_deep->bytes == NULL && left_deep->nbytes == n);

    unsigned char buf[32];
    memset(buf, 0x55, sizeof(buf));
    actBytesCopyTo(buf, right_deep);
    CHECK(memcmp(buf, want, n) == 0 && buf[n] == 0x55);

    CHECK(bytes_chunks_are(left_deep, want, 3));
    CHECK(bytes_chunks_are(right_deep, want, 3));

    unsigned char *copy = NULL;
    const unsigned char *r = actBytesRead(c, &copy);
    CHECK(r == c->bytes && copy == NULL);
    r = actBytesRead(left_deep, &copy);
    CHECK(copy != NULL && r == copy && memcmp(r, want, n) == 0);
    free(copy);

    B_bytes flat = actBytesFlat(right_deep);
    CHECK(flat->bytes != NULL && flat->nbytes == n && memcmp(flat->bytes, want, n) == 0);
    CHECK(actBytesFlat(flat) == flat);

    B_Hashable wit = (B_Hashable)B_HashableD_bytesG_witness;
    CHECK(B_hash(wit, left_deep) == B_hash(wit, flat) && B_hash(wit, right_deep) == B_hash(wit, flat));

    B_hasher h1 = B_hasherG_new(7);
    B_hasherD_update(h1, left_deep);
    B_hasherD_update(h1, c);
    B_hasher h2 = B_hasherG_new(7);
    B_hasherD_update(h2, flat);
    B_hasherD_update(h2, c);
    CHECK(B_hasherD_finalize(h1) == B_hasherD_finalize(h2));

    CHECK(GC_get_kind_and_size(left_deep, NULL) == ACTON_GC_CLASS_KIND);
    CHECK(names_words(B_bytesG_methods.$GCdescr, offsetof(struct B_bytesN, left), offsetof(struct B_bytesN, right)));
    return true;
}

B_str str_nodesQ_flat_str_node(B_list parts) {
    B_str res = NULL;
    for (int64_t i = 0; i < parts->length; i++) {
        B_str s = (B_str)parts->data[i];
        if (s->nbytes == 0)
            continue;
        res = res == NULL ? s : str_node(res, s);
    }
    return res == NULL ? actStrFromCString("") : actStrFlat(res);
}

B_bytes str_nodesQ_flat_bytes_node(B_list parts) {
    B_bytes res = NULL;
    for (int64_t i = 0; i < parts->length; i++) {
        B_bytes b = (B_bytes)parts->data[i];
        if (b->nbytes == 0)
            continue;
        res = res == NULL ? b : bytes_node(res, b);
    }
    return res == NULL ? actBytesFromCString("") : actBytesFlat(res);
}
