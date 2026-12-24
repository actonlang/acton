#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/mman.h>
#include <unistd.h>

// base links utf8proc as a static library and installs its header
#include "utf8proc.h"

// The vector loops of str_simd.zig
int64_t zig_str_utf8_chars(const unsigned char *p, int64_t n);
int64_t zig_str_char_starts(const unsigned char *p, int64_t n);
int64_t zig_str_skip_chars(const unsigned char *p, int64_t n, int64_t k);
int64_t zig_str_skip_chars_back(const unsigned char *p, int64_t end, int64_t k);

void str_simdQ___ext_init__() {
}

static uint64_t rng_state = 0x9e3779b97f4a7c15;

// xorshift64
static uint64_t rng(void) {
    rng_state ^= rng_state << 13;
    rng_state ^= rng_state >> 7;
    rng_state ^= rng_state << 17;
    return rng_state;
}

// The end of a readable page that an unreadable page follows, so that a loop
// that reads past the end of its input crashes
static unsigned char *page_end;

static unsigned char *at_page_end(const unsigned char *s, int64_t n) {
    if (page_end == NULL) {
        long size = sysconf(_SC_PAGESIZE);
        unsigned char *m = mmap(NULL, 2 * size, PROT_READ | PROT_WRITE, MAP_PRIVATE | MAP_ANON, -1, 0);
        if (m == MAP_FAILED || mprotect(m + size, size, PROT_NONE) != 0)
            $RAISE((B_BaseException)B_ValueErrorG_new(actStrFromCString("no page for the inputs")));
        page_end = m + size;
    }
    unsigned char *p = page_end - n;
    memcpy(p, s, n);
    return p;
}

// The start of a readable page that an unreadable page comes before, so that
// a loop that reads before the start of its input crashes
static unsigned char *page_start;

static unsigned char *at_page_start(const unsigned char *s, int64_t n) {
    if (page_start == NULL) {
        long size = sysconf(_SC_PAGESIZE);
        unsigned char *m = mmap(NULL, 2 * size, PROT_READ | PROT_WRITE, MAP_PRIVATE | MAP_ANON, -1, 0);
        if (m == MAP_FAILED || mprotect(m, size, PROT_NONE) != 0)
            $RAISE((B_BaseException)B_ValueErrorG_new(actStrFromCString("no page for the inputs")));
        page_start = m + size;
    }
    memcpy(page_start, s, n);
    return page_start;
}

// A description of an input where a vector loop and a plain loop differ
static B_str mismatch(const char *what, const unsigned char *s, int64_t n, int64_t got, int64_t want) {
    char buf[300];
    int k = snprintf(buf, sizeof buf, "%s of %lld bytes is %lld, not %lld:",
                     what, (long long)n, (long long)got, (long long)want);
    for (int64_t i = 0; i < n && k < (int)sizeof buf - 8; i++)
        k += snprintf(buf + k, sizeof buf - k, " %02x", s[i]);
    return actStrFromCStringCopy(buf);
}

static int64_t count_byte(const unsigned char *s, int64_t n, unsigned char c) {
    int64_t k = 0;
    for (int64_t i = 0; i < n; i++)
        k += s[i] == c;
    return k;
}

// The number of bytes c in s[0..n) by count of bytes, which counts one byte
// in a vector loop
static int64_t bytes_count(unsigned char *s, int64_t n, unsigned char c) {
    struct B_bytes b = {&B_bytesG_methods, n, s};
    struct B_bytes sub = {&B_bytesG_methods, 1, &c};
    return B_bytesD_count(&b, &sub, 0, n);
}

B_str str_simdQ_count_byte_mismatch() {
    static const unsigned char some[] = {'A', ',', 0, 0xff};
    unsigned char s[300];
    for (int round = 0; round < 20000; round++) {
        // Every length first, then random ones
        int64_t n = round < 300 ? round : rng() % 300;
        // Bytes of a few values, so that many of them match
        int kinds = 1 + rng() % 4;
        for (int64_t i = 0; i < n; i++)
            s[i] = some[rng() % kinds];
        unsigned char c = rng() % 2 ? some[rng() % 4] : rng();
        int64_t want = count_byte(s, n, c);
        int64_t got = bytes_count(s, n, c);
        if (got != want)
            return mismatch("count", s, n, got, want);
        got = bytes_count(at_page_end(s, n), n, c);
        if (got != want)
            return mismatch("count at a page end", s, n, got, want);
    }
    // A lane of the count holds 255 rounds of 64 bytes
    int64_t n = 3 * 255 * 64 + 77;
    unsigned char *l = malloc(n);
    memset(l, 'A', n);
    int64_t got = bytes_count(l, n, 'A');
    int64_t want = n;
    if (got == want) {
        for (int64_t i = 0; i < n; i++)
            l[i] = rng() % 2 ? 'A' : 'B';
        got = bytes_count(l, n, 'A');
        want = count_byte(l, n, 'A');
    }
    B_str res = got == want ? actStrFromCString("") : mismatch("count of a long input", l, n, got, want);
    free(l);
    return res;
}

// The number of chars in s[0..n) by utf8proc_iterate, or -1 where it finds
// invalid UTF-8
static int64_t utf8_chars(const unsigned char *s, int64_t n) {
    int64_t nchars = 0;
    for (int64_t i = 0; i < n; nchars++) {
        utf8proc_int32_t cp;
        utf8proc_ssize_t size = utf8proc_iterate(s + i, n - i, &cp);
        if (size < 0)
            return -1;
        i += size;
    }
    return nchars;
}

// NULL if the vector loop counts the chars of s[0..n) as utf8proc_iterate
// does, both where s is and at the end of a page
static B_str check_utf8(const unsigned char *s, int64_t n) {
    int64_t want = utf8_chars(s, n);
    int64_t got = zig_str_utf8_chars(s, n);
    if (got != want)
        return mismatch("char count", s, n, got, want);
    got = zig_str_utf8_chars(at_page_end(s, n), n);
    if (got != want)
        return mismatch("char count at a page end", s, n, got, want);
    return NULL;
}

// Random valid UTF-8 of at most max bytes. Kinds 0 to 3 are chars of 1 to 4
// bytes, kind 4 a mix of them and kind 5 ASCII with a few other chars.
static int64_t random_utf8(unsigned char *s, int64_t max, int kind) {
    int64_t n = 0;
    while (1) {
        int bytes = kind < 4 ? kind + 1 : kind == 4 ? 1 + rng() % 4 : rng() % 32 ? 1 : 2 + rng() % 3;
        utf8proc_int32_t cp;
        if (bytes == 1)
            cp = rng() % 0x80;
        else if (bytes == 2)
            cp = 0x80 + rng() % (0x800 - 0x80);
        else if (bytes == 3)
            do cp = 0x800 + rng() % (0x10000 - 0x800); while (cp >= 0xd800 && cp < 0xe000);
        else
            cp = 0x10000 + rng() % (0x110000 - 0x10000);
        unsigned char c[4];
        utf8proc_ssize_t size = utf8proc_encode_char(cp, c);
        if (n + size > max)
            return n;
        memcpy(s + n, c, size);
        n += size;
    }
}

// s[0..n) with one change, which most often makes it invalid: a byte
// replaced, a bit flipped, a byte added or removed, or the end cut off.
// Returns the new length.
static int64_t mutate(unsigned char *s, int64_t n) {
    int64_t at = n > 0 ? rng() % n : 0;
    switch (n > 0 ? rng() % 5 : 2) {
    case 0:
        s[at] = rng();
        return n;
    case 1:
        s[at] ^= 1 << rng() % 8;
        return n;
    case 2:
        memmove(s + at + 1, s + at, n - at);
        s[at] = rng();
        return n + 1;
    case 3:
        memmove(s + at, s + at + 1, n - at - 1);
        return n - 1;
    default:
        return at;
    }
}

B_str str_simdQ_utf8_chars_mismatch() {
    unsigned char s[512];
    B_str m;
    // Every input of 1 or 2 bytes
    for (int a = 0; a < 256; a++) {
        s[0] = a;
        if ((m = check_utf8(s, 1)))
            return m;
        for (int b = 0; b < 256; b++) {
            s[1] = b;
            if ((m = check_utf8(s, 2)))
                return m;
        }
    }
    // Every input of 3 or 4 bytes from the bytes at the edges of the rules
    static const unsigned char edge[] = {
        0x00, 0x7f, 0x80, 0x8f, 0x90, 0x9f, 0xa0, 0xbf, 0xc0, 0xc1, 0xc2, 0xdf,
        0xe0, 0xe1, 0xec, 0xed, 0xee, 0xef, 0xf0, 0xf1, 0xf3, 0xf4, 0xf5, 0xff,
    };
    int ne = sizeof edge;
    for (int x = 0; x < ne * ne * ne * ne; x++) {
        for (int i = 0, k = x; i < 4; i++, k /= ne)
            s[i] = edge[k % ne];
        if ((m = check_utf8(s, 4)))
            return m;
        if (x < ne * ne * ne && (m = check_utf8(s, 3)))
            return m;
    }
    // Valid chars at the limits of each length, and each kind of invalid UTF-8
    static const char *seqs[] = {
        "\xc2\x80", "\xdf\xbf", "\xe0\xa0\x80", "\xed\x9f\xbf", "\xee\x80\x80",
        "\xef\xbf\xbf", "\xf0\x90\x80\x80", "\xf4\x8f\xbf\xbf",
        // A continuation byte without a lead byte
        "\x80", "\xbf", "\xc2\x80\x80",
        // A char cut short, or with a lead byte where a continuation byte belongs
        "\xc2", "\xe1\x80", "\xf1\x80\x80", "\xe1\xc2\x80",
        // A char in more bytes than it needs
        "\xc0\x80", "\xc1\xbf", "\xe0\x9f\xbf", "\xf0\x8f\xbf\xbf",
        // A surrogate
        "\xed\xa0\x80", "\xed\xbf\xbf",
        // Above 0x10ffff
        "\xf4\x90\x80\x80", "\xf5\x80\x80\x80", "\xff",
    };
    // Each of them at each place in the blocks of 16 and 64 bytes, after
    // chars of each length and before nothing, ASCII or other chars
    static const char *fills[] = {"x", "\xc3\xa9", "\xe2\x82\xac", "\xf0\x9f\x98\x80"};
    for (size_t q = 0; q < sizeof seqs / sizeof seqs[0]; q++) {
        int64_t qn = strlen(seqs[q]);
        for (size_t f = 0; f < sizeof fills / sizeof fills[0]; f++) {
            int64_t fn = strlen(fills[f]);
            for (int64_t k = 0; k <= 100; k++) {
                for (int after = 0; after < 3; after++) {
                    int64_t n = 0;
                    while (n + fn <= k) {
                        memcpy(s + n, fills[f], fn);
                        n += fn;
                    }
                    while (n < k)
                        s[n++] = 'x';
                    memcpy(s + n, seqs[q], qn);
                    n += qn;
                    for (int i = 0; i < 40 && after > 0; i += 2) {
                        s[n++] = after == 1 ? 'y' : 0xc3;
                        s[n++] = after == 1 ? 'y' : 0xa9;
                    }
                    if ((m = check_utf8(s, n)))
                        return m;
                }
            }
        }
    }
    // Random valid text of each kind, of every length up to 300 bytes first,
    // and the same text with one change
    for (int round = 0; round < 20000; round++) {
        int64_t n = random_utf8(s, round < 300 ? round : rng() % 300, round % 6);
        if ((m = check_utf8(s, n)))
            return m;
        n = mutate(s, n);
        if ((m = check_utf8(s, n)))
            return m;
    }
    return actStrFromCString("");
}

// The number of bytes in s[0..n) that start a char
static int64_t char_starts(const unsigned char *s, int64_t n) {
    int64_t k = 0;
    for (int64_t i = 0; i < n; i++)
        k += (s[i] & 0xc0) != 0x80;
    return k;
}

// The offset of the char k chars after the char at s, or n if s[0..n) holds
// k chars or fewer
static int64_t skip_chars(const unsigned char *s, int64_t n, int64_t k) {
    for (int64_t i = 0; i < n; i++) {
        if ((s[i] & 0xc0) != 0x80) {
            if (k == 0)
                return i;
            k--;
        }
    }
    return n;
}

// The offset of the char k chars before the end of s[0..n), or 0 if s[0..n)
// holds k chars or fewer
static int64_t skip_chars_back(const unsigned char *s, int64_t n, int64_t k) {
    int64_t i = n;
    while (k > 0 && i > 0) {
        i--;
        if ((s[i] & 0xc0) != 0x80)
            k--;
    }
    return i;
}

// NULL if the vector loops count the chars of s[0..n) and skip k chars of it
// from its start and from its end as the plain loops do, both where s is and
// at the end or the start of a page
static B_str check_walk(const unsigned char *s, int64_t n, int64_t k) {
    const unsigned char *e = n <= 4096 ? at_page_end(s, n) : s;
    int64_t want = char_starts(s, n);
    int64_t got = zig_str_char_starts(s, n);
    if (got == want)
        got = zig_str_char_starts(e, n);
    if (got != want)
        return mismatch("char starts", s, n, got, want);
    want = skip_chars(s, n, k);
    got = zig_str_skip_chars(s, n, k);
    if (got == want)
        got = zig_str_skip_chars(e, n, k);
    if (got != want) {
        char what[40];
        snprintf(what, sizeof what, "skip of %lld chars", (long long)k);
        return mismatch(what, s, n, got, want);
    }
    want = skip_chars_back(s, n, k);
    got = zig_str_skip_chars_back(s, n, k);
    if (got == want && n <= 4096)
        got = zig_str_skip_chars_back(at_page_start(s, n), n, k);
    if (got != want) {
        char what[40];
        snprintf(what, sizeof what, "skip back of %lld chars", (long long)k);
        return mismatch(what, s, n, got, want);
    }
    return NULL;
}

B_str str_simdQ_char_walk_mismatch() {
    unsigned char s[1200];
    B_str m;
    // Random valid text of each kind and of every length up to 300 bytes,
    // skipped by each number of chars up to one past its end
    for (int64_t n0 = 0; n0 < 300; n0++) {
        int64_t n = random_utf8(s, n0, n0 % 6);
        int64_t chars = char_starts(s, n);
        for (int64_t k = 0; k <= chars + 1; k++)
            if ((m = check_walk(s, n, k)))
                return m;
    }
    // Longer random text, skipped by a few chars, by all of them and by a
    // random number of them
    for (int round = 0; round < 3000; round++) {
        int64_t n = random_utf8(s, rng() % 1200, round % 6);
        int64_t chars = char_starts(s, n);
        int64_t ks[] = {0, 1, 15, 16, 17, chars - 1, chars, chars + 1, rng() % (chars + 1)};
        for (size_t i = 0; i < sizeof ks / sizeof ks[0]; i++)
            if (ks[i] >= 0 && (m = check_walk(s, n, ks[i])))
                return m;
    }
    // Any bytes, for the count of char starts
    for (int round = 0; round < 3000; round++) {
        int64_t n = rng() % 300;
        for (int64_t i = 0; i < n; i++)
            s[i] = rng();
        if ((m = check_walk(s, n, 0)))
            return m;
    }
    // A lane of the count holds 255 rounds of 64 bytes
    int64_t n = 3 * 255 * 64 + 78;
    unsigned char *l = malloc(n);
    for (int64_t i = 0; i < n; i += 2) {
        l[i] = 0xc3;
        l[i + 1] = 0xa9;
    }
    m = check_walk(l, n, n / 2 - 7);
    if (m == NULL)
        m = check_walk(l, n, n / 2);
    free(l);
    return m ? m : actStrFromCString("");
}

// The types that splitlines and split are methods of
enum type { STR, BYTES, BYTEARRAY };

// The line breaks of splitlines: \n and \r, and in a str also \v, \f and the
// separators 0x1c to 0x1e
static int is_line_break(enum type t, unsigned char c) {
    return c == '\n' || c == '\r' || (t == STR && (c == 0x0b || c == 0x0c || (c >= 0x1c && c <= 0x1e)));
}

// The white space of split in ASCII: \t, \n, \v, \f, \r and space, and in a
// str also the separators 0x1c to 0x1f
static int is_ascii_space(enum type t, unsigned char c) {
    return (c >= 0x09 && c <= 0x0d) || c == ' ' || (t == STR && c >= 0x1c && c <= 0x1f);
}

// Whether item k of lst, a list of type t, holds the bytes p[0..n), which
// are ASCII if it is a str
static int item_is(enum type t, B_list lst, int64_t k, const unsigned char *p, int64_t n) {
    if (k >= lst->length)
        return 0;
    if (t == STR) {
        B_str x = (B_str)lst->data[k];
        return x->nbytes == n && x->nchars == n && memcmp(x->bytes, p, n) == 0;
    }
    if (t == BYTES) {
        B_bytes x = (B_bytes)lst->data[k];
        return x->nbytes == n && memcmp(x->bytes, p, n) == 0;
    }
    B_bytearray x = (B_bytearray)lst->data[k];
    return x->nbytes == n && memcmp(x->str, p, n) == 0;
}

// A description of an input where a method of type t and a plain loop find a
// different item k
static B_str item_mismatch(enum type t, const char *what, const unsigned char *s, int64_t n, int64_t k) {
    static const char *types[] = {"str", "bytes", "bytearray"};
    char buf[300];
    int c = snprintf(buf, sizeof buf, "%s %lld in a %s of %lld bytes differs:",
                     what, (long long)k, types[t], (long long)n);
    for (int64_t i = 0; i < n && c < (int)sizeof buf - 8; i++)
        c += snprintf(buf + c, sizeof buf - c, " %02x", s[i]);
    return actStrFromCStringCopy(buf);
}

// NULL if splitlines, with and without the line breaks, and split at white
// space find in the str, bytes or bytearray of the bytes s[0..n) the lines
// and words that plain loops find, both where s is and at the end of a page
static B_str check_lines_words(enum type t, const unsigned char *s, int64_t n) {
    for (int at_end = 0; at_end < (n <= 4096 ? 2 : 1); at_end++) {
        unsigned char *p = at_end ? at_page_end(s, n) : (unsigned char *)s;
        struct B_str str = {&B_strG_methods, n, n, p};
        struct B_bytes bytes = {&B_bytesG_methods, n, p};
        struct B_bytearray bytearray = {&B_bytearrayG_methods, p, n, n};
        for (int keep = 0; keep < 2; keep++) {
            const char *what = keep ? "line with its break" : "line";
            B_bool keepends = keep ? B_True : B_False;
            B_list lines = t == STR ? B_strD_splitlines(&str, keepends)
                : t == BYTES ? B_bytesD_splitlines(&bytes, keepends) : B_bytearrayD_splitlines(&bytearray, keepends);
            int64_t k = 0;
            int64_t b = 0;
            for (int64_t i = 0; i < n;) {
                if (!is_line_break(t, s[i])) {
                    i++;
                    continue;
                }
                // \r\n ends a line as one
                int64_t brk = s[i] == '\r' && i + 1 < n && s[i + 1] == '\n' ? 2 : 1;
                if (!item_is(t, lines, k, s + b, (keep ? i + brk : i) - b))
                    return item_mismatch(t, what, s, n, k);
                k++;
                i += brk;
                b = i;
            }
            if (b < n && !item_is(t, lines, k++, s + b, n - b))
                return item_mismatch(t, what, s, n, k - 1);
            if (lines->length != k)
                return mismatch("line count", s, n, lines->length, k);
        }
        B_list words = t == STR ? B_strD_split(&str, NULL, NULL)
            : t == BYTES ? B_bytesD_split(&bytes, NULL, NULL) : B_bytearrayD_split(&bytearray, NULL, NULL);
        int64_t k = 0;
        for (int64_t i = 0; i < n;) {
            while (i < n && is_ascii_space(t, s[i]))
                i++;
            if (i == n)
                break;
            int64_t b = i;
            while (i < n && !is_ascii_space(t, s[i]))
                i++;
            if (!item_is(t, words, k, s + b, i - b))
                return item_mismatch(t, "word", s, n, k);
            k++;
        }
        if (words->length != k)
            return mismatch("word count", s, n, words->length, k);
    }
    return NULL;
}

// The check of the ASCII bytes s[0..n) in each type, and then of the same
// bytes with the high bit set in about one of eight, which only bytes and
// bytearray can hold
static B_str check_types(unsigned char *s, int64_t n) {
    B_str m = check_lines_words(STR, s, n);
    for (int high = 0; high < 2 && m == NULL; high++) {
        for (int64_t i = 0; i < n && high; i++)
            s[i] |= rng() % 8 ? 0 : 0x80;
        m = check_lines_words(BYTES, s, n);
        if (m == NULL)
            m = check_lines_words(BYTEARRAY, s, n);
    }
    return m;
}

B_str str_simdQ_lines_words_mismatch() {
    // Plain chars, each line break, white space that breaks no line and
    // other control chars
    static const unsigned char some[] = {'a', 'b', '\n', '\r', 0x0b, 0x0c, 0x1c, 0x1d, 0x1e,
                                         ' ', '\t', 0x1f, 0x00, 0x08, 0x0e, 0x1b, 0x7f};
    unsigned char s[300];
    B_str m;
    // Every length first, then random ones, with a few kinds of bytes or all
    // of them, everywhere or now and then among plain chars
    for (int round = 0; round < 20000; round++) {
        int64_t n = round < 300 ? round : rng() % 300;
        int kinds = 1 + rng() % sizeof some;
        int sparse = rng() % 2;
        for (int64_t i = 0; i < n; i++)
            s[i] = sparse && rng() % 16 ? 'a' : some[rng() % kinds];
        if ((m = check_types(s, n)))
            return m;
    }
    // Each ASCII byte at each place in the blocks of 16 and 64 bytes
    for (int c = 0; c < 128; c++) {
        for (int64_t at = 0; at < 70; at++) {
            int64_t n = at + 1 + rng() % 20;
            memset(s, 'x', n);
            s[at] = c;
            if ((m = check_types(s, n)))
                return m;
        }
    }
    // A lane of the word count holds 255 rounds of 16 bytes: words of one
    // byte, and random bytes
    int64_t n = 3 * 255 * 16 + 77;
    unsigned char *l = malloc(n);
    for (int64_t i = 0; i < n; i++)
        l[i] = i % 2 ? ' ' : 'a';
    m = check_types(l, n);
    for (int64_t i = 0; i < n; i++)
        l[i] = some[rng() % sizeof some];
    if (m == NULL)
        m = check_types(l, n);
    free(l);
    return m ? m : actStrFromCString("");
}

// The bytes of s[0..n) mapped as upper (m 0), lower (m 1) or capitalize
// (m 2) map them, written to out
static void map_case(unsigned char *out, const unsigned char *s, int64_t n, int m) {
    for (int64_t i = 0; i < n; i++) {
        unsigned char c = s[i];
        int up = m == 0 || (m == 2 && i == 0);
        out[i] = up ? (c >= 'a' && c <= 'z' ? c - 32 : c) : (c >= 'A' && c <= 'Z' ? c + 32 : c);
    }
}

// The first offset where a[0..n) and b[0..n) differ, or n
static int64_t first_difference(const unsigned char *a, const unsigned char *b, int64_t n) {
    int64_t i = 0;
    while (i < n && a[i] == b[i])
        i++;
    return i;
}

// The classes of isalnum (0), isalpha (1), isdigit and isdecimal (2),
// isprintable (3) and isspace of bytes (4) and of a str (5), and the ASCII
// letters of islower (6) and isupper (7)
static int in_class(int class, unsigned char c) {
    int letter = (unsigned)((c | 0x20) - 'a') < 26;
    int digit = (unsigned)(c - '0') < 10;
    int space = (c >= 0x09 && c <= 0x0d) || c == ' ';
    switch (class) {
    case 0: return letter || digit;
    case 1: return letter;
    case 2: return digit;
    case 3: return c >= 0x20 && c <= 0x7e;
    case 4: return space;
    case 5: return space || (c >= 0x1c && c <= 0x1f);
    case 6: return c >= 'a' && c <= 'z';
    default: return c >= 'A' && c <= 'Z';
    }
}

// Whether s[0..n) has bytes and all of them are in class
static int all_in(const unsigned char *s, int64_t n, int class) {
    for (int64_t i = 0; i < n; i++) {
        if (!in_class(class, s[i]))
            return 0;
    }
    return n > 0;
}

// Whether s[0..n) has a byte in class
static int any_in(const unsigned char *s, int64_t n, int class) {
    for (int64_t i = 0; i < n; i++) {
        if (in_class(class, s[i]))
            return 1;
    }
    return 0;
}

// NULL if the is* methods of bytes, and of a str when s[0..n) is ASCII, but
// istitle, give what plain loops give for s at p
static B_str check_classes(const unsigned char *s, unsigned char *p, int64_t n, int ascii) {
    struct B_bytes bytes = {&B_bytesG_methods, n, p};
    struct B_bytearray bytearray = {&B_bytearrayG_methods, p, n, n};
    struct B_str str = {&B_strG_methods, n, n, p};
    int lower = any_in(s, n, 6) && !any_in(s, n, 7);
    int upper = any_in(s, n, 7) && !any_in(s, n, 6);
    int64_t got[] = {B_bytesD_isalnum(&bytes), B_bytesD_isalpha(&bytes), B_bytesD_isdigit(&bytes),
                     B_bytesD_isspace(&bytes), B_bytesD_islower(&bytes), B_bytesD_isupper(&bytes),
                     B_bytearrayD_isalnum(&bytearray), B_bytearrayD_isspace(&bytearray)};
    int64_t want[] = {all_in(s, n, 0), all_in(s, n, 1), all_in(s, n, 2), all_in(s, n, 4), lower, upper,
                      all_in(s, n, 0), all_in(s, n, 4)};
    for (int k = 0; k < 8; k++) {
        if (got[k] != want[k])
            return mismatch("class of bytes", s, n, k, want[k]);
    }
    if (!ascii)
        return NULL;
    int64_t sgot[] = {B_strD_isalnum(&str), B_strD_isalpha(&str), B_strD_isdecimal(&str), B_strD_isprintable(&str),
                      B_strD_isspace(&str), B_strD_islower(&str), B_strD_isupper(&str)};
    int64_t swant[] = {all_in(s, n, 0), all_in(s, n, 1), all_in(s, n, 2), all_in(s, n, 3), all_in(s, n, 5),
                       lower, upper};
    for (int k = 0; k < 7; k++) {
        if (sgot[k] != swant[k])
            return mismatch("class of str", s, n, k, swant[k]);
    }
    return NULL;
}

// NULL if upper, lower, capitalize, the is* methods but istitle, hex and
// from_hex of bytes and upper, lower, capitalize and the is* methods of a
// str, when s[0..n) is ASCII, give what plain loops give, both where s is and
// at the end of a page
static B_str check_ascii_methods(const unsigned char *s, int64_t n) {
    static const char *names[] = {"upper", "lower", "capitalize"};
    unsigned char want[600];
    unsigned char digits[600];
    int ascii = 1;
    for (int64_t i = 0; i < n; i++)
        ascii = ascii && s[i] < 0x80;
    // The hex digits of s, in upper case where a byte of s is odd
    for (int64_t i = 0; i < n; i++) {
        const char *d = s[i] % 2 ? "0123456789ABCDEF" : "0123456789abcdef";
        digits[2 * i] = d[s[i] >> 4];
        digits[2 * i + 1] = d[s[i] & 0xf];
    }
    for (int at_end = 0; at_end < 2; at_end++) {
        unsigned char *p = at_end ? at_page_end(s, n) : (unsigned char *)s;
        struct B_bytes bytes = {&B_bytesG_methods, n, p};
        struct B_str str = {&B_strG_methods, n, n, p};
        for (int m = 0; m < 3; m++) {
            map_case(want, s, n, m);
            B_bytes got = m == 0 ? B_bytesD_upper(&bytes) : m == 1 ? B_bytesD_lower(&bytes) : B_bytesD_capitalize(&bytes);
            if (got->nbytes != n || first_difference(got->bytes, want, n) < n)
                return mismatch(names[m], s, n, first_difference(got->bytes, want, n), n);
            if (!ascii)
                continue;
            B_str sgot = m == 0 ? B_strD_upper(&str) : m == 1 ? B_strD_lower(&str) : B_strD_capitalize(&str);
            if (sgot->nbytes != n || first_difference(sgot->bytes, want, n) < n)
                return mismatch(names[m], s, n, first_difference(sgot->bytes, want, n), n);
        }
        if (B_bytesD_isascii(&bytes) != ascii)
            return mismatch("isascii", s, n, B_bytesD_isascii(&bytes), ascii);
        B_str c = check_classes(s, p, n, ascii);
        if (c)
            return c;
        B_str h = B_bytesD_hex(&bytes);
        for (int64_t i = 0; i < 2 * n; i++)
            want[i] = digits[i] | (digits[i] >= 'A' ? 0x20 : 0);
        if (h->nbytes != 2 * n || first_difference(h->bytes, want, 2 * n) < 2 * n)
            return mismatch("hex", s, n, first_difference(h->bytes, want, 2 * n), 2 * n);
        unsigned char *q = at_end ? at_page_end(digits, 2 * n) : digits;
        struct B_str hs = {&B_strG_methods, 2 * n, 2 * n, q};
        B_bytes b = B_bytesD_from_hex(&hs);
        if (b->nbytes != n || first_difference(b->bytes, s, n) < n)
            return mismatch("from_hex", s, n, first_difference(b->bytes, s, n), n);
    }
    return NULL;
}

B_str str_simdQ_ascii_methods_mismatch() {
    // Bytes next to the letters and digits, and white space
    static const unsigned char some[] = {'a', 'A', 'z', 'Z', '@', '[', '`', '{', '0', '9', '/', ':',
                                         ' ', '\t', '\r', 0x0b, 0x1c, 0x1f, 0x7e, 0x7f, 0x80, 0xff};
    unsigned char s[300];
    B_str m;
    // Every length first, then random ones, of any bytes, or of a few kinds
    // of bytes everywhere or now and then among letters, digits or spaces
    for (int round = 0; round < 5000; round++) {
        int64_t n = round < 300 ? round : rng() % 300;
        int any = rng() % 4 == 0;
        int kinds = 1 + rng() % sizeof some;
        int sparse = rng() % 2;
        unsigned char plain = "aA1 "[rng() % 4];
        for (int64_t i = 0; i < n; i++) {
            unsigned char c = rng();
            s[i] = any ? c : sparse && rng() % 16 ? plain : some[c % kinds];
        }
        if ((m = check_ascii_methods(s, n)))
            return m;
    }
    // Each byte at each place in the blocks of 8, 16 and 64 bytes, among
    // letters of either case, digits or spaces
    for (int c = 0; c < 256; c++) {
        for (int64_t at = 0; at < 140; at += at < 40 ? 1 : 7) {
            int64_t n = at + 1 + rng() % 80;
            memset(s, "aA1 "[rng() % 4], n);
            s[at] = c;
            if ((m = check_ascii_methods(s, n)))
                return m;
        }
    }
    return actStrFromCString("");
}
