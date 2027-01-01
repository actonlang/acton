// The one variadic function of base, for C extensions and rts.c. Zig cannot
// define one on every target that Acton builds for, so it is in C.

#include <stdarg.h>

#include "builtin.h"

// The str that vsnprintf makes of its arguments
B_str $FORMAT(const char *format, ...) {
    va_list args, sizing;
    va_start(args, format);
    va_copy(sizing, args);
    int size = vsnprintf(NULL, 0, format, sizing);
    va_end(sizing);
    // vsnprintf writes a NUL after the text, for which the value gets one
    // byte more than it keeps
    B_str res = actStrUnfilled(0, size < 0 ? 0 : (int64_t)size + 1);
    if (size >= 0)
        vsnprintf((char *)res->bytes, (size_t)size + 1, format, args);
    va_end(args);
    return str_printed(res, size);
}
