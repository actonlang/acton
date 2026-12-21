#if defined(__APPLE__)
#include <malloc/malloc.h>
#elif defined(__GLIBC__)
#include <malloc.h>
#endif

void str_node_entry_pointsQ___ext_init__() {}

int64_t str_node_entry_pointsQ_str_form(B_str s) {
    if (s->bytes == NULL)
        return 3;
    if (s->bytes == (unsigned char *)s + 32)
        return 0;
    return s->base == NULL ? 2 : 1;
}

int64_t str_node_entry_pointsQ_bytes_form(B_bytes b) {
    if (b->bytes == NULL)
        return 3;
    if (b->bytes == (unsigned char *)b + 32)
        return 0;
    return b->base == NULL ? 2 : 1;
}

// malloc_zone_statistics sums every zone, and mallinfo every arena; large
// blocks that glibc maps on their own are counted in hblkhd
int64_t str_node_entry_pointsQ_malloc_in_use() {
#if defined(__APPLE__)
    malloc_statistics_t st;
    malloc_zone_statistics(NULL, &st);
    return (int64_t)st.size_in_use;
#elif defined(__GLIBC__)
    struct mallinfo m = mallinfo();
    return (int64_t)(unsigned)m.uordblks + (int64_t)(unsigned)m.hblkhd;
#else
    return -1;
#endif
}
