#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/mman.h>
#include <unistd.h>

// The vector loops of str_simd.zig
int64_t zig_str_count_byte(const unsigned char *p, int64_t n, unsigned char c);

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
        int64_t got = zig_str_count_byte(s, n, c);
        if (got != want)
            return mismatch("count", s, n, got, want);
        got = zig_str_count_byte(at_page_end(s, n), n, c);
        if (got != want)
            return mismatch("count at a page end", s, n, got, want);
    }
    // A lane of the count holds 255 rounds of 64 bytes
    int64_t n = 3 * 255 * 64 + 77;
    unsigned char *l = malloc(n);
    memset(l, 'A', n);
    int64_t got = zig_str_count_byte(l, n, 'A');
    int64_t want = n;
    if (got == want) {
        for (int64_t i = 0; i < n; i++)
            l[i] = rng() % 2 ? 'A' : 'B';
        got = zig_str_count_byte(l, n, 'A');
        want = count_byte(l, n, 'A');
    }
    B_str res = got == want ? actStrFromCString("") : mismatch("count of a long input", l, n, got, want);
    free(l);
    return res;
}
