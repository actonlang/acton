#include <string.h>

void c_string_conversionsQ___ext_init__() {
}

#define CHECK(condition) do { \
    if (!(condition)) \
        $RAISE((B_BaseException)B_ValueErrorG_new(actStrFromCString(#condition))); \
} while (0)

bool c_string_conversionsQ_check_strings() {
    static char text[] = "A\xc3\xa5\0B";
    B_str shared = actStrFromCString(text);
    CHECK(shared->bytes == (unsigned char *)text);
    CHECK(shared->nbytes == 3 && shared->nchars == 2);
    B_str bounded = actStrFromCStringLength(text, 5);
    CHECK(bounded->bytes == (unsigned char *)text);
    CHECK(bounded->nbytes == 5 && bounded->nchars == 4);

    B_str filled = actStrUnfilled(2, 3);
    CHECK(filled->nbytes == 3 && filled->nchars == 2);
    memcpy(filled->bytes, "A\xc3\xa5", 3);
    CHECK(B_str_eq(filled, shared));

    char temporary[] = "before";
    B_str copied = actStrFromCStringCopy(temporary);
    temporary[0] = 'X';
    CHECK(copied->nbytes == 6 && memcmp(copied->bytes, "before", 6) == 0);

    // LengthCopy accepts an input without a terminator.
    char slice[] = {'A', '\xc3', '\xa5', 0, 'B'};
    copied = actStrFromCStringLengthCopy(slice, sizeof(slice));
    slice[0] = 'X';
    CHECK(copied->nbytes == 5 && copied->nchars == 4);
    CHECK(memcmp(copied->bytes, text, 5) == 0);

    B_str empty = actStrFromCString("");
    CHECK(empty->nbytes == 0 && empty->nchars == 0);
    CHECK(empty == actStrFromCStringCopy(""));
    CHECK(empty == actStrFromCStringLength("", 0));
    CHECK(empty == actStrFromCStringLengthCopy(text, 0));

    // The constructors share immutable ASCII singletons. Each entry of the
    // table is written once, before it is borrowed.
    static char ascii[128][2];
    for (int code = 0; code < 128; code++) {
        char *one = ascii[code];
        one[0] = code;
        one[1] = 0;
        B_str character = actStrFromCStringLength(one, 1);
        CHECK(character->nbytes == 1 && character->nchars == 1);
        CHECK(character->bytes[0] == code);
        CHECK(character == actStrFromCStringLengthCopy(one, 1));
        if (code != 0) {
            CHECK(character == actStrFromCString(one));
            CHECK(character == actStrFromCStringCopy(one));
        }
    }
    return true;
}

bool c_string_conversionsQ_check_bytes() {
    char temporary[] = "before";
    B_bytes copied = actBytesFromCStringCopy(temporary);
    temporary[0] = 'X';
    // bytes data is nbytes long with no terminator after it, so only the
    // data is compared
    CHECK(copied->nbytes == 6 && memcmp(copied->bytes, "before", 6) == 0);

    char slice[] = {'A', 0, 'B'};
    copied = actBytesFromCStringLengthCopy(slice, sizeof(slice));
    slice[0] = 'X';
    CHECK(copied->nbytes == 3 && memcmp(copied->bytes, "A\0B", 3) == 0);

    static const char shared[] = "before\0after";
    B_bytes borrowed = actBytesFromCString(shared);
    CHECK(borrowed->bytes == (const unsigned char *)shared && borrowed->nbytes == 6);
    borrowed = actBytesFromCStringLength(shared, 12);
    CHECK(borrowed->bytes == (const unsigned char *)shared && borrowed->nbytes == 12);
    copied = actBytesFromCStringCopy("");
    CHECK(copied->nbytes == 0);
    copied = actBytesFromCStringLengthCopy("", 0);
    CHECK(copied->nbytes == 0);

    B_bytes filled = actBytesUnfilled(3);
    CHECK(filled->nbytes == 3);
    memcpy(filled->bytes, "A\0B", 3);
    CHECK(memcmp(filled->bytes, "A\0B", 3) == 0);
    CHECK(actBytesUnfilled(0)->nbytes == 0);
    return true;
}

#undef CHECK

// Whether a value is one block of the collector: its 32-byte header with
// its bytes right behind it
bool c_string_conversionsQ_is_block(B_str s) {
    return GC_base(s) == (void *)s && s->bytes == (unsigned char *)s + 32;
}

bool c_string_conversionsQ_is_bytes_block(B_bytes b) {
    return GC_base(b) == (void *)b && b->bytes == (unsigned char *)b + 32;
}

B_str c_string_conversionsQ_from_c(B_bytes data, int64_t mode) {
    // bytes do not promise the terminator needed by the C string
    // constructors. The borrowing ones, modes 0 and 2, take permanent
    // storage, so their buffer is never freed.
    char *str = malloc(data->nbytes + 1);
    if (str == NULL)
        $RAISE((B_BaseException)B_ValueErrorG_new(actStrFromCString("from_c: out of memory")));
    memcpy(str, data->bytes, data->nbytes);
    str[data->nbytes] = '\0';
    B_str res;
    switch (mode) {
        case 0: return actStrFromCString(str);
        case 1: res = actStrFromCStringCopy(str); break;
        case 2: return actStrFromCStringLength(str, data->nbytes);
        default: res = actStrFromCStringLengthCopy(str, data->nbytes); break;
    }
    free(str);
    return res;
}
