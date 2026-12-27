/*
 * Copyright (C) 2019-2021 Data Ductus AB
 *
 * Redistribution and use in source and binary forms, with or without modification, are permitted provided that the following conditions are met:
 *
 * 1. Redistributions of source code must retain the above copyright notice, this list of conditions and the following disclaimer.
 *
 * 2. Redistributions in binary form must reproduce the above copyright notice, this list of conditions and the following disclaimer in the documentation and/or other materials provided with the distribution.
 *
 * 3. Neither the name of the copyright holder nor the names of its contributors may be used to endorse or promote products derived from this software without specific prior written permission.
 *
 * THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDERS AND CONTRIBUTORS "AS IS" AND ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT LIMITED TO, THE IMPLIED WARRANTIES OF MERCHANTABILITY AND FITNESS FOR A PARTICULAR PURPOSE ARE DISCLAIMED. IN NO EVENT SHALL THE COPYRIGHT HOLDER OR CONTRIBUTORS BE LIABLE FOR ANY DIRECT, INDIRECT, INCIDENTAL, SPECIAL, EXEMPLARY, OR CONSEQUENTIAL DAMAGES (INCLUDING, BUT NOT LIMITED TO, PROCUREMENT OF SUBSTITUTE GOODS OR SERVICES; LOSS OF USE, DATA, OR PROFITS; OR BUSINESS INTERRUPTION) HOWEVER CAUSED AND ON ANY THEORY OF LIABILITY, WHETHER IN CONTRACT, STRICT LIABILITY, OR TORT (INCLUDING NEGLIGENCE OR OTHERWISE) ARISING IN ANY WAY OUT OF THE USE OF THIS SOFTWARE, EVEN IF ADVISED OF THE POSSIBILITY OF SUCH DAMAGE.
 */

#include <stdlib.h>
#include <string.h>
#include <stdio.h>
#include <limits.h>
#include <ctype.h>
#include <wchar.h>

#include <strings.h>

#define GC_THREADS 1
#include "gc.h"

#include "utf8proc.h"

// Vector loops in str_simd.zig
int64_t zig_str_utf8_chars(const unsigned char *p, int64_t n);
int64_t zig_str_char_starts(const unsigned char *p, int64_t n);
int64_t zig_str_skip_chars(const unsigned char *p, int64_t n, int64_t k);

static struct B_ValueError B_str_invalid_utf8_error =
    STATIC_EXCEPTION(B_ValueError, "Unicode decode error");
struct B_ValueError B_str_invalid_center_fill_error =
    STATIC_EXCEPTION(B_ValueError, "center: fill string not single char");
struct B_ValueError B_str_expandtabs_too_long_error =
    STATIC_EXCEPTION(B_ValueError, "expandtabs: result too long");
struct B_ValueError B_str_too_long_error =
    STATIC_EXCEPTION(B_ValueError, "result too long");
struct B_ValueError B_str_invalid_ljust_fill_error =
    STATIC_EXCEPTION(B_ValueError, "ljust: fill str not single char");
struct B_ValueError B_str_invalid_rjust_fill_error =
    STATIC_EXCEPTION(B_ValueError, "rjust: fill string not single char");
struct B_ValueError B_str_empty_separator_error =
    STATIC_EXCEPTION(B_ValueError, "split: separator is empty string");
struct B_MemoryError B_str_allocation_failed_error =
    STATIC_EXCEPTION(B_MemoryError, "memory allocation failed");
struct B_ValueError B_str_invalid_bytearray_center_fill_error =
    STATIC_EXCEPTION(B_ValueError, "center: fill bytearray not single char");
struct B_ValueError B_str_odd_hex_length_error =
    STATIC_EXCEPTION(B_ValueError, "from_hex: hex string must have even length");
struct B_ValueError B_str_invalid_hex_error =
    STATIC_EXCEPTION(B_ValueError, "from_hex: invalid hex character");
struct B_ValueError B_str_invalid_bytearray_ljust_fill_error =
    STATIC_EXCEPTION(B_ValueError, "bytearray ljust: fill array not single char");
struct B_ValueError B_str_empty_bytearray_separator_error =
    STATIC_EXCEPTION(B_ValueError, "split for bytearray: separator is empty string");
static struct B_ValueError B_str_invalid_bytearray_value_error =
    STATIC_EXCEPTION(B_ValueError, "setitem for bytearray: value outside [0..255]");
static struct B_ValueError B_str_invalid_bytearray_insert_error =
    STATIC_EXCEPTION(B_ValueError, "insert for bytearray: value outside [0..255]");
static struct B_ValueError B_str_invalid_bytearray_append_error =
    STATIC_EXCEPTION(B_ValueError, "append for bytearray: value outside [0..255]");
static struct B_ValueError B_str_invalid_bytearray_slice_error =
    STATIC_EXCEPTION(B_ValueError, "setslice for bytearray: illegal slice");
static struct B_ValueError B_str_invalid_bytes_value_error =
    STATIC_EXCEPTION(B_ValueError, "bytes constructor: element outside [0..255]");
static struct B_ValueError B_str_negative_collection_length_error =
    STATIC_EXCEPTION(B_ValueError, "collection length must be non-negative");
struct B_ValueError B_str_invalid_bytes_center_fill_error =
    STATIC_EXCEPTION(B_ValueError, "center: fill bytes not single char");
struct B_ValueError B_str_invalid_bytes_ljust_fill_error =
    STATIC_EXCEPTION(B_ValueError, "bytes ljust: fill array not single char");
struct B_ValueError B_str_empty_bytes_separator_error =
    STATIC_EXCEPTION(B_ValueError, "split for bytes: separator is empty string");
static struct B_ValueError B_str_invalid_code_point_error =
    STATIC_EXCEPTION(B_ValueError, "chr: argument is not a valid Unicode code point");
static struct B_ValueError B_str_invalid_ord_error =
    STATIC_EXCEPTION(B_ValueError, "ord: argument is not a single Unicode char");
static struct B_ValueError B_str_invalid_format_error =
    STATIC_EXCEPTION(B_ValueError, "Invalid format string");

// Auxiliaries, some used for both str and bytearray implementations ////////////////////////////////////////////////////////

static unsigned char nul = 0;

struct B_str null_struct = {&B_strG_methods,0,0,&nul};

static B_str null_str = &null_struct;
// Prebuilt immutable one-byte ASCII strings used by indexing and iteration.
#define ASCII_CHAR_TABLE_SIZE 128
static unsigned char ascii_char_data[ASCII_CHAR_TABLE_SIZE][2] = {
    [1] = {1, 0},
    [2] = {2, 0},
    [3] = {3, 0},
    [4] = {4, 0},
    [5] = {5, 0},
    [6] = {6, 0},
    [7] = {7, 0},
    [8] = {8, 0},
    [9] = {9, 0},
    [10] = {10, 0},
    [11] = {11, 0},
    [12] = {12, 0},
    [13] = {13, 0},
    [14] = {14, 0},
    [15] = {15, 0},
    [16] = {16, 0},
    [17] = {17, 0},
    [18] = {18, 0},
    [19] = {19, 0},
    [20] = {20, 0},
    [21] = {21, 0},
    [22] = {22, 0},
    [23] = {23, 0},
    [24] = {24, 0},
    [25] = {25, 0},
    [26] = {26, 0},
    [27] = {27, 0},
    [28] = {28, 0},
    [29] = {29, 0},
    [30] = {30, 0},
    [31] = {31, 0},
    [32] = {32, 0},
    [33] = {33, 0},
    [34] = {34, 0},
    [35] = {35, 0},
    [36] = {36, 0},
    [37] = {37, 0},
    [38] = {38, 0},
    [39] = {39, 0},
    [40] = {40, 0},
    [41] = {41, 0},
    [42] = {42, 0},
    [43] = {43, 0},
    [44] = {44, 0},
    [45] = {45, 0},
    [46] = {46, 0},
    [47] = {47, 0},
    [48] = {48, 0},
    [49] = {49, 0},
    [50] = {50, 0},
    [51] = {51, 0},
    [52] = {52, 0},
    [53] = {53, 0},
    [54] = {54, 0},
    [55] = {55, 0},
    [56] = {56, 0},
    [57] = {57, 0},
    [58] = {58, 0},
    [59] = {59, 0},
    [60] = {60, 0},
    [61] = {61, 0},
    [62] = {62, 0},
    [63] = {63, 0},
    [64] = {64, 0},
    [65] = {65, 0},
    [66] = {66, 0},
    [67] = {67, 0},
    [68] = {68, 0},
    [69] = {69, 0},
    [70] = {70, 0},
    [71] = {71, 0},
    [72] = {72, 0},
    [73] = {73, 0},
    [74] = {74, 0},
    [75] = {75, 0},
    [76] = {76, 0},
    [77] = {77, 0},
    [78] = {78, 0},
    [79] = {79, 0},
    [80] = {80, 0},
    [81] = {81, 0},
    [82] = {82, 0},
    [83] = {83, 0},
    [84] = {84, 0},
    [85] = {85, 0},
    [86] = {86, 0},
    [87] = {87, 0},
    [88] = {88, 0},
    [89] = {89, 0},
    [90] = {90, 0},
    [91] = {91, 0},
    [92] = {92, 0},
    [93] = {93, 0},
    [94] = {94, 0},
    [95] = {95, 0},
    [96] = {96, 0},
    [97] = {97, 0},
    [98] = {98, 0},
    [99] = {99, 0},
    [100] = {100, 0},
    [101] = {101, 0},
    [102] = {102, 0},
    [103] = {103, 0},
    [104] = {104, 0},
    [105] = {105, 0},
    [106] = {106, 0},
    [107] = {107, 0},
    [108] = {108, 0},
    [109] = {109, 0},
    [110] = {110, 0},
    [111] = {111, 0},
    [112] = {112, 0},
    [113] = {113, 0},
    [114] = {114, 0},
    [115] = {115, 0},
    [116] = {116, 0},
    [117] = {117, 0},
    [118] = {118, 0},
    [119] = {119, 0},
    [120] = {120, 0},
    [121] = {121, 0},
    [122] = {122, 0},
    [123] = {123, 0},
    [124] = {124, 0},
    [125] = {125, 0},
    [126] = {126, 0},
    [127] = {127, 0}
};
struct B_str ascii_char_strs[ASCII_CHAR_TABLE_SIZE] = {
    [0] = {&B_strG_methods, 1, 1, ascii_char_data[0]},
    [1] = {&B_strG_methods, 1, 1, ascii_char_data[1]},
    [2] = {&B_strG_methods, 1, 1, ascii_char_data[2]},
    [3] = {&B_strG_methods, 1, 1, ascii_char_data[3]},
    [4] = {&B_strG_methods, 1, 1, ascii_char_data[4]},
    [5] = {&B_strG_methods, 1, 1, ascii_char_data[5]},
    [6] = {&B_strG_methods, 1, 1, ascii_char_data[6]},
    [7] = {&B_strG_methods, 1, 1, ascii_char_data[7]},
    [8] = {&B_strG_methods, 1, 1, ascii_char_data[8]},
    [9] = {&B_strG_methods, 1, 1, ascii_char_data[9]},
    [10] = {&B_strG_methods, 1, 1, ascii_char_data[10]},
    [11] = {&B_strG_methods, 1, 1, ascii_char_data[11]},
    [12] = {&B_strG_methods, 1, 1, ascii_char_data[12]},
    [13] = {&B_strG_methods, 1, 1, ascii_char_data[13]},
    [14] = {&B_strG_methods, 1, 1, ascii_char_data[14]},
    [15] = {&B_strG_methods, 1, 1, ascii_char_data[15]},
    [16] = {&B_strG_methods, 1, 1, ascii_char_data[16]},
    [17] = {&B_strG_methods, 1, 1, ascii_char_data[17]},
    [18] = {&B_strG_methods, 1, 1, ascii_char_data[18]},
    [19] = {&B_strG_methods, 1, 1, ascii_char_data[19]},
    [20] = {&B_strG_methods, 1, 1, ascii_char_data[20]},
    [21] = {&B_strG_methods, 1, 1, ascii_char_data[21]},
    [22] = {&B_strG_methods, 1, 1, ascii_char_data[22]},
    [23] = {&B_strG_methods, 1, 1, ascii_char_data[23]},
    [24] = {&B_strG_methods, 1, 1, ascii_char_data[24]},
    [25] = {&B_strG_methods, 1, 1, ascii_char_data[25]},
    [26] = {&B_strG_methods, 1, 1, ascii_char_data[26]},
    [27] = {&B_strG_methods, 1, 1, ascii_char_data[27]},
    [28] = {&B_strG_methods, 1, 1, ascii_char_data[28]},
    [29] = {&B_strG_methods, 1, 1, ascii_char_data[29]},
    [30] = {&B_strG_methods, 1, 1, ascii_char_data[30]},
    [31] = {&B_strG_methods, 1, 1, ascii_char_data[31]},
    [32] = {&B_strG_methods, 1, 1, ascii_char_data[32]},
    [33] = {&B_strG_methods, 1, 1, ascii_char_data[33]},
    [34] = {&B_strG_methods, 1, 1, ascii_char_data[34]},
    [35] = {&B_strG_methods, 1, 1, ascii_char_data[35]},
    [36] = {&B_strG_methods, 1, 1, ascii_char_data[36]},
    [37] = {&B_strG_methods, 1, 1, ascii_char_data[37]},
    [38] = {&B_strG_methods, 1, 1, ascii_char_data[38]},
    [39] = {&B_strG_methods, 1, 1, ascii_char_data[39]},
    [40] = {&B_strG_methods, 1, 1, ascii_char_data[40]},
    [41] = {&B_strG_methods, 1, 1, ascii_char_data[41]},
    [42] = {&B_strG_methods, 1, 1, ascii_char_data[42]},
    [43] = {&B_strG_methods, 1, 1, ascii_char_data[43]},
    [44] = {&B_strG_methods, 1, 1, ascii_char_data[44]},
    [45] = {&B_strG_methods, 1, 1, ascii_char_data[45]},
    [46] = {&B_strG_methods, 1, 1, ascii_char_data[46]},
    [47] = {&B_strG_methods, 1, 1, ascii_char_data[47]},
    [48] = {&B_strG_methods, 1, 1, ascii_char_data[48]},
    [49] = {&B_strG_methods, 1, 1, ascii_char_data[49]},
    [50] = {&B_strG_methods, 1, 1, ascii_char_data[50]},
    [51] = {&B_strG_methods, 1, 1, ascii_char_data[51]},
    [52] = {&B_strG_methods, 1, 1, ascii_char_data[52]},
    [53] = {&B_strG_methods, 1, 1, ascii_char_data[53]},
    [54] = {&B_strG_methods, 1, 1, ascii_char_data[54]},
    [55] = {&B_strG_methods, 1, 1, ascii_char_data[55]},
    [56] = {&B_strG_methods, 1, 1, ascii_char_data[56]},
    [57] = {&B_strG_methods, 1, 1, ascii_char_data[57]},
    [58] = {&B_strG_methods, 1, 1, ascii_char_data[58]},
    [59] = {&B_strG_methods, 1, 1, ascii_char_data[59]},
    [60] = {&B_strG_methods, 1, 1, ascii_char_data[60]},
    [61] = {&B_strG_methods, 1, 1, ascii_char_data[61]},
    [62] = {&B_strG_methods, 1, 1, ascii_char_data[62]},
    [63] = {&B_strG_methods, 1, 1, ascii_char_data[63]},
    [64] = {&B_strG_methods, 1, 1, ascii_char_data[64]},
    [65] = {&B_strG_methods, 1, 1, ascii_char_data[65]},
    [66] = {&B_strG_methods, 1, 1, ascii_char_data[66]},
    [67] = {&B_strG_methods, 1, 1, ascii_char_data[67]},
    [68] = {&B_strG_methods, 1, 1, ascii_char_data[68]},
    [69] = {&B_strG_methods, 1, 1, ascii_char_data[69]},
    [70] = {&B_strG_methods, 1, 1, ascii_char_data[70]},
    [71] = {&B_strG_methods, 1, 1, ascii_char_data[71]},
    [72] = {&B_strG_methods, 1, 1, ascii_char_data[72]},
    [73] = {&B_strG_methods, 1, 1, ascii_char_data[73]},
    [74] = {&B_strG_methods, 1, 1, ascii_char_data[74]},
    [75] = {&B_strG_methods, 1, 1, ascii_char_data[75]},
    [76] = {&B_strG_methods, 1, 1, ascii_char_data[76]},
    [77] = {&B_strG_methods, 1, 1, ascii_char_data[77]},
    [78] = {&B_strG_methods, 1, 1, ascii_char_data[78]},
    [79] = {&B_strG_methods, 1, 1, ascii_char_data[79]},
    [80] = {&B_strG_methods, 1, 1, ascii_char_data[80]},
    [81] = {&B_strG_methods, 1, 1, ascii_char_data[81]},
    [82] = {&B_strG_methods, 1, 1, ascii_char_data[82]},
    [83] = {&B_strG_methods, 1, 1, ascii_char_data[83]},
    [84] = {&B_strG_methods, 1, 1, ascii_char_data[84]},
    [85] = {&B_strG_methods, 1, 1, ascii_char_data[85]},
    [86] = {&B_strG_methods, 1, 1, ascii_char_data[86]},
    [87] = {&B_strG_methods, 1, 1, ascii_char_data[87]},
    [88] = {&B_strG_methods, 1, 1, ascii_char_data[88]},
    [89] = {&B_strG_methods, 1, 1, ascii_char_data[89]},
    [90] = {&B_strG_methods, 1, 1, ascii_char_data[90]},
    [91] = {&B_strG_methods, 1, 1, ascii_char_data[91]},
    [92] = {&B_strG_methods, 1, 1, ascii_char_data[92]},
    [93] = {&B_strG_methods, 1, 1, ascii_char_data[93]},
    [94] = {&B_strG_methods, 1, 1, ascii_char_data[94]},
    [95] = {&B_strG_methods, 1, 1, ascii_char_data[95]},
    [96] = {&B_strG_methods, 1, 1, ascii_char_data[96]},
    [97] = {&B_strG_methods, 1, 1, ascii_char_data[97]},
    [98] = {&B_strG_methods, 1, 1, ascii_char_data[98]},
    [99] = {&B_strG_methods, 1, 1, ascii_char_data[99]},
    [100] = {&B_strG_methods, 1, 1, ascii_char_data[100]},
    [101] = {&B_strG_methods, 1, 1, ascii_char_data[101]},
    [102] = {&B_strG_methods, 1, 1, ascii_char_data[102]},
    [103] = {&B_strG_methods, 1, 1, ascii_char_data[103]},
    [104] = {&B_strG_methods, 1, 1, ascii_char_data[104]},
    [105] = {&B_strG_methods, 1, 1, ascii_char_data[105]},
    [106] = {&B_strG_methods, 1, 1, ascii_char_data[106]},
    [107] = {&B_strG_methods, 1, 1, ascii_char_data[107]},
    [108] = {&B_strG_methods, 1, 1, ascii_char_data[108]},
    [109] = {&B_strG_methods, 1, 1, ascii_char_data[109]},
    [110] = {&B_strG_methods, 1, 1, ascii_char_data[110]},
    [111] = {&B_strG_methods, 1, 1, ascii_char_data[111]},
    [112] = {&B_strG_methods, 1, 1, ascii_char_data[112]},
    [113] = {&B_strG_methods, 1, 1, ascii_char_data[113]},
    [114] = {&B_strG_methods, 1, 1, ascii_char_data[114]},
    [115] = {&B_strG_methods, 1, 1, ascii_char_data[115]},
    [116] = {&B_strG_methods, 1, 1, ascii_char_data[116]},
    [117] = {&B_strG_methods, 1, 1, ascii_char_data[117]},
    [118] = {&B_strG_methods, 1, 1, ascii_char_data[118]},
    [119] = {&B_strG_methods, 1, 1, ascii_char_data[119]},
    [120] = {&B_strG_methods, 1, 1, ascii_char_data[120]},
    [121] = {&B_strG_methods, 1, 1, ascii_char_data[121]},
    [122] = {&B_strG_methods, 1, 1, ascii_char_data[122]},
    [123] = {&B_strG_methods, 1, 1, ascii_char_data[123]},
    [124] = {&B_strG_methods, 1, 1, ascii_char_data[124]},
    [125] = {&B_strG_methods, 1, 1, ascii_char_data[125]},
    [126] = {&B_strG_methods, 1, 1, ascii_char_data[126]},
    [127] = {&B_strG_methods, 1, 1, ascii_char_data[127]}
};




struct B_bytes null_bytes_struct = {&B_bytesG_methods,0,&nul};

// Allocate the data of a str, bytes or bytearray. Its length can be up to
// MAX_STR_LEN, far more than there is memory for.
static unsigned char *alloc_data(size_t nbytes) {
    unsigned char *p = acton_malloc_atomic(nbytes);
    if (p == NULL && nbytes > 0)
        RAISE_EXC(&B_str_allocation_failed_error);
    return p;
}

// A str or bytes that str.c makes is one block: a header of BLOCK_HEADER
// bytes with its data right behind it, and no base field. The pointers in
// the header lead to the class, which is static, and into the block itself,
// so the block is pointer-free. A bytes header, 24 bytes, is padded to the
// size of a str header, so that the data of both start at the same offset.
#define BLOCK_HEADER 32
_Static_assert(offsetof(struct B_str, base) == BLOCK_HEADER, "a str block's header ends before base");
_Static_assert(offsetof(struct B_bytes, base) < BLOCK_HEADER, "a bytes header fits a block's header");

// A block of class methods for a str or bytes of nbytes bytes, whose other
// header fields the caller fills: from the pointer-free kind with $class
// stored first, as acton_new allocates it for GC_I_PTRFREE, but raising
// MemoryError when the collector has no memory for it, which a long value
// can meet
static void *alloc_block(const void *methods, int64_t nbytes) {
    void *p = acton_malloc_atomic(BLOCK_HEADER + (size_t)nbytes);
    if (p == NULL)
        RAISE_EXC(&B_str_allocation_failed_error);
    *(const void **)p = methods;
    return p;
}

// The block that holds the bytes of s: s itself when they follow its header,
// else its base, which is NULL for bytes in permanent storage. A block has
// no base field, so it is read only when the bytes lie elsewhere.
static B_str str_block(B_str s) {
    return s->bytes == (unsigned char *)s + BLOCK_HEADER ? s : s->base;
}

static B_bytes bytes_block(B_bytes b) {
    return b->bytes == (unsigned char *)b + BLOCK_HEADER ? b : b->base;
}

// A view of class methods, size bytes from the class kind: $class stored
// first, as acton_new stores it, and every other word zero. For viewOf in
// str.zig, which cannot call acton_new and allocates a view one word longer
// than its struct (str_describe).
void *str_new_view(const void *methods, size_t size) {
    return acton_new(size, methods, ACTON_GC_CLASS_KIND);
}

// Stores the descriptors of str and bytes, by which the collector marks the
// views and nodes, of the class kind: the word of a view's base and a node's
// left, and the word of a node's right, which a view, allocated one word
// longer than its struct, holds as zero. Not bytes, which in a view points
// into the block that base holds and in a node is NULL. Blocks and borrowed
// headers are of the pointer-free kind, which the collector does not scan.
// The extension initialization of __builtin__ calls it before the module
// initialization describes the classes, which leaves a descriptor that a
// class has as it is.
_Static_assert(offsetof(struct B_strN, left) == offsetof(struct B_str, base), "a str node's left is a view's base");
_Static_assert(offsetof(struct B_strN, right) == sizeof(struct B_str), "a str node's right is past a view's struct");
_Static_assert(offsetof(struct B_bytesN, left) == offsetof(struct B_bytes, base), "a bytes node's left is a view's base");
_Static_assert(offsetof(struct B_bytesN, right) == sizeof(struct B_bytes), "a bytes node's right is past a view's struct");
// The kind that the field list of str or bytes gives, as $NEW would allocate
// a value in, is the class kind, which marks a value by these descriptors
// whatever its form
_Static_assert(ACTON_GC_KIND(struct B_str, B_strG_GCFIELDS) == ACTON_GC_CLASS_KIND,
               "the field list of str must give the class kind");
_Static_assert(ACTON_GC_KIND(struct B_bytes, B_bytesG_GCFIELDS) == ACTON_GC_CLASS_KIND,
               "the field list of bytes must give the class kind");
void str_describe(void) {
    GC_word str_bm[GC_BITMAP_SIZE(struct B_strN)] = {0};
    GC_set_bit(str_bm, offsetof(struct B_strN, left) / sizeof(GC_word));
    GC_set_bit(str_bm, offsetof(struct B_strN, right) / sizeof(GC_word));
    B_strG_methods.$GCdescr = acton_gc_descriptor(str_bm, GC_SIZEOF_IN_PTRS(struct B_strN));
    GC_word bytes_bm[GC_BITMAP_SIZE(struct B_bytesN)] = {0};
    GC_set_bit(bytes_bm, offsetof(struct B_bytesN, left) / sizeof(GC_word));
    GC_set_bit(bytes_bm, offsetof(struct B_bytesN, right) / sizeof(GC_word));
    B_bytesG_methods.$GCdescr = acton_gc_descriptor(bytes_bm, GC_SIZEOF_IN_PTRS(struct B_bytesN));
}

// str, bytes and bytearray data is nbytes long, with nothing after it; NUL is
// an ordinary byte. A str or bytes is one block, a bytearray a header and its
// data, which can grow. unfilled in str.zig makes str, bytes and bytearray
// objects as these macros do: keep the two in step.
#define NEW_UNFILLED_STR(nm, nchrs, nbtes)      \
    assert((nbtes) >= (nchrs));                 \
    nm = alloc_block(&B_strG_methods, nbtes);   \
    (nm)->nchars = (nchrs);                     \
    (nm)->nbytes = (nbtes);                     \
    (nm)->bytes = (unsigned char *)(nm) + BLOCK_HEADER

#define NEW_UNFILLED_BYTEARRAY(nm, nbtes)       \
    nm = acton_new(sizeof(struct B_bytearray), &B_bytearrayG_methods, \
                   ACTON_GC_KIND(struct B_bytearray, B_bytearrayG_GCFIELDS)); \
    (nm)->nbytes = (nbtes);                     \
    (nm)->capacity = (nbtes);                   \
    (nm)->str = alloc_data(nbtes)

#define NEW_UNFILLED_BYTES(nm, nbtes)           \
    nm = alloc_block(&B_bytesG_methods, nbtes); \
    (nm)->nbytes = (nbtes);                     \
    (nm)->bytes = (unsigned char *)(nm) + BLOCK_HEADER

// The length of a result is computed in 64 bits and checked with this before
// allocating it. The terms added up are lengths, which are at most
// MAX_STR_LEN, and counts and widths checked on their own first, multiplied by
// at most 4, so the sum can't overflow. A count times a length can, and is
// checked by division instead.
static void check_result_len(int64_t nbytes) {
    if (nbytes > MAX_STR_LEN)
        RAISE_EXC(&B_str_too_long_error);
}

B_str actStrUnfilled(int64_t nchars, int64_t nbytes) {
    check_result_len(nbytes);
    B_str res;
    NEW_UNFILLED_STR(res, nchars, nbytes);
    return res;
}

B_bytes actBytesUnfilled(int64_t len) {
    check_result_len(len);
    B_bytes res;
    NEW_UNFILLED_BYTES(res, len);
    return res;
}

// Reading str and bytes //////////////////////////////////////////////////////

// A walk of a value of ACT_CHUNKS_AHEAD_BYTES or more finds leaves up to
// CHUNKS_FIND ahead of the one it hands out, each prefetched, and
// prefetches the bytes of the leaf CHUNKS_LOAD ahead, whose header has
// loaded by then, into the second level cache: in a tree larger than the
// caches, the walk would otherwise wait on memory for the header and the
// bytes of every leaf. It finds one leaf ahead at its first step and twice
// as many at each step after, up to CHUNKS_FIND, so that a walk that stops
// early, as a comparison of values that differ in their first leaf does,
// reads no more than it hands out.
//
// A walk of a smaller value, whose leaves are likely in the caches, hands
// out one leaf at a time with no prefetch. A walk where the leaf
// CHUNKS_LOAD ahead has been the one before it CHUNKS_SAME times in a row,
// as in a value repeated with *, stops finding leaves ahead, which there
// cost more than they gain, and goes on one leaf at a time once it has
// handed out those it found.
//
// The subtrees still to walk are the first sp entries of the stack, and
// in a walk that finds leaves ahead the first asp, with sp 0. The step of
// actChunkNext takes the next leaf from the first sp entries, and where
// there are none, in a walk that finds leaves ahead, calls chunks_ahead,
// out of line: so it is as small as a walk that finds no leaves ahead
// needs, and inlines into the loops that call it.
//
// These numbers and ACT_CHUNKS_AHEAD_BYTES were measured on an Apple M4
// Pro only, and another processor may want others. The bound follows the
// size of the caches. CHUNKS_LOAD_BYTES follows how many misses the
// processor keeps in flight and how far its own prefetcher runs ahead: a
// leaf of 2048 bytes takes 17 prefetches with lines of 128 bytes, and 33
// with lines of 64. CHUNKS_FIND and CHUNKS_LOAD follow how long memory
// takes against the work at each leaf, and the hint into the second level
// cache what the processor does with it (PREFETCHT1 on x86_64). The trees
// of test/perf/src/string_ropes.act, balanced from 4 to 128 MiB and
// random, show what each gains, and the trees of one shared leaf in
// string_operations.act, at 8 KiB and 1 GiB, what a walk costs where the
// work at each leaf is least.
#define CHUNKS_FIND 8
#define CHUNKS_LOAD 4
#define CHUNKS_SAME 8
// The bytes of a leaf prefetched, at most: all of a leaf that + copies
// together from two of at most STR_COPY_LIMIT bytes
#define CHUNKS_LOAD_BYTES 2048
// The bytes that a prefetch loads, a cache line: 128 on Apple's arm64
// processors and 64 on most others
#if defined(__APPLE__) && defined(__aarch64__)
#define CHUNKS_LINE 128
#else
#define CHUNKS_LINE 64
#endif
_Static_assert((CHUNKS_FIND & (CHUNKS_FIND - 1)) == 0, "want doubles up to CHUNKS_FIND");
// The two leaves of a node of depth 1 are found together, one more than
// CHUNKS_FIND at most
_Static_assert(CHUNKS_FIND + 1 <= ACT_CHUNKS_AHEAD, "the leaves found fit in ahead");
_Static_assert((ACT_CHUNKS_AHEAD & (ACT_CHUNKS_AHEAD - 1)) == 0, "ahead is a ring of a power of two");

static void chunks_start(act_chunks *it, $WORD v, int64_t nbytes, bool is_bytes) {
    it->value = v;
    it->pos = 0;
    it->sp = 0;
    it->asp = 0;
    it->is_bytes = is_bytes;
    it->want = 0;
    it->head = 0;
    it->count = 0;
    it->same = 0;
    it->loaded = NULL;
    if (nbytes == 0)
        return;
    it->stack[0] = v;
    if (nbytes >= ACT_CHUNKS_AHEAD_BYTES) {
        it->asp = 1;
        it->want = 1;
    } else {
        it->sp = 1;
    }
}

void actStrChunks(act_chunks *it, B_str s) {
    chunks_start(it, s, s->nbytes, false);
}

void actBytesChunks(act_chunks *it, B_bytes b) {
    chunks_start(it, b, b->nbytes, true);
}

// The fields of a str or bytes that a walk reads
static inline unsigned char *walk_bytes($WORD x, bool is_bytes) {
    return is_bytes ? ((B_bytes)x)->bytes : ((B_str)x)->bytes;
}

static inline int64_t walk_nbytes($WORD x, bool is_bytes) {
    return is_bytes ? ((B_bytes)x)->nbytes : ((B_str)x)->nbytes;
}

static inline $WORD walk_left($WORD x, bool is_bytes) {
    return is_bytes ? (($WORD)((B_bytesN)x)->left) : (($WORD)((B_strN)x)->left);
}

static inline $WORD walk_right($WORD x, bool is_bytes) {
    return is_bytes ? (($WORD)((B_bytesN)x)->right) : (($WORD)((B_strN)x)->right);
}

static inline int64_t walk_depth($WORD x, bool is_bytes) {
    return is_bytes ? ((B_bytesN)x)->depth : ((B_strN)x)->depth;
}

static inline void chunks_found(act_chunks *it, $WORD leaf) {
    it->ahead[(it->head + it->count++) & (ACT_CHUNKS_AHEAD - 1)] = leaf;
}

// Finds leaves until it->want of them wait or the walk ends: the leftmost
// leaf of the subtree on top of the first asp entries, whose right children
// go on the stack on the way down. Each entry is a child of a distinct node
// on the path from the root to the next leaf, so the stack holds no more
// entries than the value is deep, plus one. A node's children are never
// empty, so no leaf is. Both children of a node of depth 1 are leaves,
// found without reading them.
static inline void chunks_find(act_chunks *it, bool is_bytes) {
    while (it->count < it->want && it->asp > 0) {
        $WORD x = it->stack[--it->asp];
        while (walk_bytes(x, is_bytes) == NULL) {
            $WORD left = walk_left(x, is_bytes);
            $WORD right = walk_right(x, is_bytes);
            __builtin_prefetch(right);
            if (walk_depth(x, is_bytes) == 1) {
                __builtin_prefetch(left);
                chunks_found(it, left);
                x = right;
                break;
            }
            it->stack[it->asp++] = right;
            x = left;
        }
        chunks_found(it, x);
    }
}

// Prefetches into the second level cache each line that holds some of the
// first CHUNKS_LOAD_BYTES bytes of leaf y: one step of a line from the first
// byte, and the line of the last byte, which the steps miss when the first
// byte does not start a line
static inline void chunks_load($WORD y, bool is_bytes) {
    const unsigned char *d = walk_bytes(y, is_bytes);
    int64_t m = walk_nbytes(y, is_bytes);
    if (m > CHUNKS_LOAD_BYTES)
        m = CHUNKS_LOAD_BYTES;
    for (int64_t o = 0; o < m; o += CHUNKS_LINE)
        __builtin_prefetch(d + o, 0, 2);
    __builtin_prefetch(d + m - 1, 0, 2);
}

// The leftmost leaf of the subtree on top of the first sp entries, sp > 0,
// whose right children go on the stack on the way down
static inline $WORD chunks_step(act_chunks *it, bool is_bytes) {
    $WORD x = it->stack[--it->sp];
    while (walk_bytes(x, is_bytes) == NULL) {
        it->stack[it->sp++] = walk_right(x, is_bytes);
        x = walk_left(x, is_bytes);
    }
    return x;
}

// The next leaf where the first sp entries are none, or NULL after the
// last: of a walk that finds leaves ahead, or at the end of the walk. A
// walk that has stopped finding leaves ahead and has handed out those it
// found moves the subtrees still to walk to the first sp entries.
static inline $WORD chunks_ahead_next(act_chunks *it, bool is_bytes) {
    if (it->same < CHUNKS_SAME) {
        chunks_find(it, is_bytes);
        if (it->want < CHUNKS_FIND)
            it->want *= 2;
        if (it->count > CHUNKS_LOAD) {
            $WORD y = it->ahead[(it->head + CHUNKS_LOAD) & (ACT_CHUNKS_AHEAD - 1)];
            if (y != it->loaded) {
                it->loaded = y;
                it->same = 0;
                chunks_load(y, is_bytes);
            } else {
                it->same++;
            }
        }
    }
    if (it->count > 0) {
        $WORD x = it->ahead[it->head];
        it->head = (it->head + 1) & (ACT_CHUNKS_AHEAD - 1);
        it->count--;
        return x;
    }
    it->sp = it->asp;
    it->asp = 0;
    it->want = 0;
    return it->sp > 0 ? chunks_step(it, is_bytes) : NULL;
}

// Out of line, and with the leaf as its result, so that the locals the
// caller of actChunkNext passes stay in registers
__attribute__((noinline)) static $WORD chunks_ahead(act_chunks *it) {
    return it->is_bytes ? chunks_ahead_next(it, true) : chunks_ahead_next(it, false);
}

static inline void chunks_hand_out(act_chunks *it, $WORD x, const unsigned char **p, int64_t *n, bool is_bytes) {
    *p = walk_bytes(x, is_bytes);
    *n = walk_nbytes(x, is_bytes);
    it->pos += *n;
}

bool actChunkNext(act_chunks *it, const unsigned char **p, int64_t *n) {
    if (it->sp == 0) {
        if (it->want == 0)
            return false;
        $WORD x = chunks_ahead(it);
        if (x == NULL)
            return false;
        chunks_hand_out(it, x, p, n, it->is_bytes);
    } else if (it->is_bytes) {
        chunks_hand_out(it, chunks_step(it, true), p, n, true);
    } else {
        chunks_hand_out(it, chunks_step(it, false), p, n, false);
    }
    return true;
}

static void copy_chunks(unsigned char *dst, act_chunks *it) {
    const unsigned char *p;
    int64_t n;
    while (actChunkNext(it, &p, &n)) {
        memcpy(dst, p, n);
        dst += n;
    }
}

// Out of line, as is actBytesCopyTo, so that the cursor is on the stack
// only while they copy. Callers allocate dst first, and a cursor inlined
// into one would be on the stack during that allocation with what earlier
// calls left there: the collector scans it, and keeps alive what a stale
// pointer in it points to, as an earlier result.
__attribute__((noinline)) void actStrCopyTo(unsigned char *dst, B_str s) {
    if (s->bytes != NULL) {
        memcpy(dst, s->bytes, s->nbytes);
        return;
    }
    act_chunks it;
    actStrChunks(&it, s);
    copy_chunks(dst, &it);
}

__attribute__((noinline)) void actBytesCopyTo(unsigned char *dst, B_bytes b) {
    if (b->bytes != NULL) {
        memcpy(dst, b->bytes, b->nbytes);
        return;
    }
    act_chunks it;
    actBytesChunks(&it, b);
    copy_chunks(dst, &it);
}

B_str actStrFlatten(B_str s) {
    B_str res;
    NEW_UNFILLED_STR(res, s->nchars, s->nbytes);
    actStrCopyTo(res->bytes, s);
    return res;
}

B_bytes actBytesFlatten(B_bytes b) {
    B_bytes res;
    NEW_UNFILLED_BYTES(res, b->nbytes);
    actBytesCopyTo(res->bytes, b);
    return res;
}

// A node holds at least two bytes, so the copy is never of size 0
const unsigned char *actStrRead(B_str s, unsigned char *volatile *copy) {
    if (s->bytes != NULL)
        return s->bytes;
    unsigned char *buf = malloc((size_t)s->nbytes);
    if (buf == NULL)
        RAISE_EXC(&B_str_allocation_failed_error);
    actStrCopyTo(buf, s);
    *copy = buf;
    return buf;
}

const unsigned char *actBytesRead(B_bytes b, unsigned char *volatile *copy) {
    if (b->bytes != NULL)
        return b->bytes;
    unsigned char *buf = malloc((size_t)b->nbytes);
    if (buf == NULL)
        RAISE_EXC(&B_str_allocation_failed_error);
    actBytesCopyTo(buf, b);
    *copy = buf;
    return buf;
}

// The order of the bytes of two values, compared run by run where their
// leaves overlap, as memcmp orders them, a shorter value first when it is a
// prefix of the other
static int chunks_compare(act_chunks *ia, act_chunks *ib) {
    const unsigned char *pa = NULL, *pb = NULL;
    int64_t na = 0, nb = 0;
    while (true) {
        bool end_a = na == 0 && !actChunkNext(ia, &pa, &na);
        bool end_b = nb == 0 && !actChunkNext(ib, &pb, &nb);
        if (end_a || end_b)
            return (int)end_b - (int)end_a;
        int64_t n = na < nb ? na : nb;
        int order = memcmp(pa, pb, n);
        if (order != 0)
            return order;
        pa += n;
        pb += n;
        na -= n;
        nb -= n;
    }
}

// Whether a and b, of the same length, hold the same bytes, compared run by
// run where their leaves overlap
bool B_str_eq_leaves(B_str a, B_str b) {
    act_chunks ia, ib;
    actStrChunks(&ia, a);
    actStrChunks(&ib, b);
    return chunks_compare(&ia, &ib) == 0;
}

static bool bytes_eq_leaves(B_bytes a, B_bytes b) {
    act_chunks ia, ib;
    actBytesChunks(&ia, a);
    actBytesChunks(&ib, b);
    return chunks_compare(&ia, &ib) == 0;
}

// The caller has checked that s holds n bytes
bool B_str_eq_lit_leaves(B_str s, const char *lit, int64_t n) {
    act_chunks it;
    actStrChunks(&it, s);
    const unsigned char *p;
    int64_t len;
    while (actChunkNext(&it, &p, &len)) {
        if (memcmp(p, lit, len) != 0)
            return false;
        lit += len;
    }
    return true;
}

// Nodes //////////////////////////////////////////////////////////////////////

// The copy limit: a result of + of at most this many bytes is flat, and +
// copies an edge leaf of at most this many bytes together with an operand.
// Every node holds more bytes than this, so a value of at most this many is
// flat.
#define STR_COPY_LIMIT 1024

// A result of + this deep or deeper is rebuilt
#define STR_DEPTH_CAP 48

// The minimum length of a balanced node of each depth: the Fibonacci numbers
// from 1 and 2, as in the cord library of libgc (CORD_init_min_len). The
// forest of a rebuild has a level for each of them, which cover every length
// of 64 bits.
#define STR_FOREST_LEVELS 92
static const uint64_t str_min_len[STR_FOREST_LEVELS] = {
    1, 2, 3, 5, 8, 13, 21, 34, 55, 89, 144, 233, 377, 610, 987, 1597,
    2584, 4181, 6765, 10946, 17711, 28657, 46368, 75025, 121393, 196418,
    317811, 514229, 832040, 1346269, 2178309, 3524578, 5702887, 9227465,
    14930352, 24157817, 39088169, 63245986, 102334155, 165580141,
    267914296, 433494437, 701408733, 1134903170, 1836311903, 2971215073,
    4807526976, 7778742049, 12586269025, 20365011074, 32951280099,
    53316291173, 86267571272, 139583862445, 225851433717, 365435296162,
    591286729879, 956722026041, 1548008755920, 2504730781961,
    4052739537881, 6557470319842, 10610209857723, 17167680177565,
    27777890035288, 44945570212853, 72723460248141, 117669030460994,
    190392490709135, 308061521170129, 498454011879264, 806515533049393,
    1304969544928657, 2111485077978050, 3416454622906707,
    5527939700884757, 8944394323791464, 14472334024676221,
    23416728348467685, 37889062373143906, 61305790721611591,
    99194853094755497, 160500643816367088, 259695496911122585,
    420196140727489673, 679891637638612258, 1100087778366101931,
    1779979416004714189, 2880067194370816120, 4660046610375530309,
    7540113804746346429, UINT64_C(12200160415121876738)
};

static int64_t str_depth(B_str s) {
    return s->bytes != NULL ? 0 : ((B_strN)s)->depth;
}

static int64_t bytes_depth(B_bytes b) {
    return b->bytes != NULL ? 0 : ((B_bytesN)b)->depth;
}

// A node of left and right, which are not empty, of the class kind
B_str str_node(B_str left, B_str right) {
    B_strN n = acton_new(sizeof(struct B_strN), &B_strG_methods, ACTON_GC_CLASS_KIND);
    n->nbytes = left->nbytes + right->nbytes;
    n->nchars = left->nchars + right->nchars;
    n->bytes = NULL;
    n->left = left;
    n->right = right;
    int64_t dl = str_depth(left);
    int64_t dr = str_depth(right);
    n->depth = 1 + (dl > dr ? dl : dr);
    return (B_str)n;
}

B_bytes bytes_node(B_bytes left, B_bytes right) {
    B_bytesN n = acton_new(sizeof(struct B_bytesN), &B_bytesG_methods, ACTON_GC_CLASS_KIND);
    n->nbytes = left->nbytes + right->nbytes;
    n->bytes = NULL;
    n->left = left;
    n->right = right;
    int64_t dl = bytes_depth(left);
    int64_t dr = bytes_depth(right);
    n->depth = 1 + (dl > dr ? dl : dr);
    return (B_bytes)n;
}

// A new flat value of the bytes of s and then t, which are flat
static B_str str_concat_copy(B_str s, B_str t) {
    B_str res;
    NEW_UNFILLED_STR(res, s->nchars + t->nchars, s->nbytes + t->nbytes);
    memcpy(res->bytes, s->bytes, s->nbytes);
    memcpy(res->bytes + s->nbytes, t->bytes, t->nbytes);
    return res;
}

static B_bytes bytes_concat_copy(B_bytes s, B_bytes t) {
    B_bytes res;
    NEW_UNFILLED_BYTES(res, s->nbytes + t->nbytes);
    memcpy(res->bytes, s->bytes, s->nbytes);
    memcpy(res->bytes + s->nbytes, t->bytes, t->nbytes);
    return res;
}

// Raises the allocation error for a value longer than the memory limit by
// which the collector sizes its heap, when that limit is known, so that no
// node is longer than a flat value that could be allocated
static void check_memory_limit(int64_t nbytes) {
    uint64_t limit = GC_get_memory_limit();
    if (limit != 0 && (uint64_t)nbytes > limit)
        RAISE_EXC(&B_str_allocation_failed_error);
}

// The rebuild serves str and bytes. These read v, a str when is_bytes is
// false and a bytes when it is true.
static bool val_is_node($WORD v, bool is_bytes) {
    return is_bytes ? ((B_bytes)v)->bytes == NULL : ((B_str)v)->bytes == NULL;
}

static int64_t val_nbytes($WORD v, bool is_bytes) {
    return is_bytes ? ((B_bytes)v)->nbytes : ((B_str)v)->nbytes;
}

static int64_t val_depth($WORD v, bool is_bytes) {
    return is_bytes ? bytes_depth(v) : str_depth(v);
}

static $WORD val_left($WORD v, bool is_bytes) {
    return is_bytes ? (($WORD)((B_bytesN)v)->left) : (($WORD)((B_strN)v)->left);
}

static $WORD val_right($WORD v, bool is_bytes) {
    return is_bytes ? (($WORD)((B_bytesN)v)->right) : (($WORD)((B_strN)v)->right);
}

static $WORD val_node($WORD left, $WORD right, bool is_bytes) {
    return is_bytes ? ($WORD)bytes_node(left, right) : ($WORD)str_node(left, right);
}

// Whether node v needs no rebuild: less deep than the cap, and at least as
// long as the minimum length of its depth
static bool val_balanced($WORD v, bool is_bytes) {
    int64_t d = val_depth(v, is_bytes);
    return d < STR_DEPTH_CAP && (uint64_t)val_nbytes(v, is_bytes) >= str_min_len[d];
}

// a and then b, either of them NULL for none: a node, or a flat copy when
// they hold no more than the copy limit together, which keeps every node
// longer than the copy limit
static $WORD val_cat($WORD a, $WORD b, bool is_bytes) {
    if (a == NULL)
        return b;
    if (b == NULL)
        return a;
    if (val_nbytes(a, is_bytes) + val_nbytes(b, is_bytes) <= STR_COPY_LIMIT)
        return is_bytes ? ($WORD)bytes_concat_copy(a, b) : ($WORD)str_concat_copy(a, b);
    return val_node(a, b, is_bytes);
}

// The forest of a rebuild: the concatenation of its levels from the highest
// to the lowest is the part of the value rebuilt so far. Level i holds a
// balanced value of at least str_min_len[i] bytes, or nothing.
struct str_forest {
    $WORD c[STR_FOREST_LEVELS];
    int64_t len[STR_FOREST_LEVELS];
};

// Adds x, balanced, of len bytes, after the values in the forest, as
// CORD_add_forest does: the lower levels are joined in front of it, and the
// sum moves up while it is long enough for the next level
static void forest_add(struct str_forest *f, $WORD x, int64_t len, bool is_bytes) {
    int i = 0;
    $WORD sum = NULL;
    int64_t sum_len = 0;
    while ((uint64_t)len > str_min_len[i + 1]) {
        if (f->c[i] != NULL) {
            sum = val_cat(f->c[i], sum, is_bytes);
            sum_len += f->len[i];
            f->c[i] = NULL;
        }
        i++;
    }
    sum = val_cat(sum, x, is_bytes);
    sum_len += len;
    while ((uint64_t)sum_len >= str_min_len[i]) {
        if (f->c[i] != NULL) {
            sum = val_cat(f->c[i], sum, is_bytes);
            sum_len += f->len[i];
            f->c[i] = NULL;
        }
        i++;
    }
    i--;
    f->c[i] = sum;
    f->len[i] = sum_len;
}

// Adds the leaves of x to the forest, and each subtree of x that is balanced
// already as a whole, as CORD_balance_insert does. A subtree that two nodes
// share is added once for each.
static void forest_insert(struct str_forest *f, $WORD x, bool is_bytes) {
    if (val_is_node(x, is_bytes) && !val_balanced(x, is_bytes)) {
        forest_insert(f, val_left(x, is_bytes), is_bytes);
        forest_insert(f, val_right(x, is_bytes), is_bytes);
        return;
    }
    forest_add(f, x, val_nbytes(x, is_bytes), is_bytes);
}

// a and then b, b NULL for a alone, rebuilt by the Fibonacci balancing of
// the cord library's CORD_balance (libgc cord/cordbscs.c), with a forest of
// a level for every length of 64 bits where the library's 48 levels stop at
// about 7.8 * 10^9 bytes. The rebuild makes nodes and copies only leaves
// that hold no more than the copy limit together.
static $WORD val_rebuild($WORD a, $WORD b, bool is_bytes) {
    struct str_forest f;
    memset(&f, 0, sizeof f);
    forest_insert(&f, a, is_bytes);
    int64_t len = val_nbytes(a, is_bytes);
    if (b != NULL) {
        forest_insert(&f, b, is_bytes);
        len += val_nbytes(b, is_bytes);
    }
    $WORD sum = NULL;
    int64_t sum_len = 0;
    for (int i = 0; sum_len != len; i++) {
        if (f.c[i] != NULL) {
            sum = val_cat(f.c[i], sum, is_bytes);
            sum_len += f.len[i];
        }
    }
    return sum;
}

// A node over s and t, which hold more than the copy limit together and
// neither of which is empty. A result STR_DEPTH_CAP or more deep is rebuilt:
// s alone when t is flat, so that the last leaf stays where + finds it, and
// else both. A node of a value with itself that fails the balance test
// holds two references to its rebuild.
static $WORD val_join($WORD s, $WORD t, bool is_bytes) {
    if (s == t && val_is_node(s, is_bytes) && !val_balanced(s, is_bytes))
        s = t = val_rebuild(s, NULL, is_bytes);
    int64_t ds = val_depth(s, is_bytes);
    int64_t dt = val_depth(t, is_bytes);
    if ((ds > dt ? ds : dt) + 1 < STR_DEPTH_CAP)
        return val_node(s, t, is_bytes);
    if (!val_is_node(t, is_bytes))
        return val_node(val_rebuild(s, NULL, is_bytes), t, is_bytes);
    return val_rebuild(s, t, is_bytes);
}

// The leaf of s that holds byte b, 0 <= b < s->nbytes, and in *start the
// offset in s of the leaf's first byte
static B_str str_leaf_at(B_str s, int64_t b, int64_t *start) {
    int64_t off = 0;
    while (s->bytes == NULL) {
        B_strN n = (B_strN)s;
        if (b - off < n->left->nbytes) {
            s = n->left;
        } else {
            off += n->left->nbytes;
            s = n->right;
        }
    }
    *start = off;
    return s;
}

static B_bytes bytes_leaf_at(B_bytes s, int64_t b, int64_t *start) {
    int64_t off = 0;
    while (s->bytes == NULL) {
        B_bytesN n = (B_bytesN)s;
        if (b - off < n->left->nbytes) {
            s = n->left;
        } else {
            off += n->left->nbytes;
            s = n->right;
        }
    }
    *start = off;
    return s;
}

// Concatenation of many values ///////////////////////////////////////////////

static int64_t val_nchars($WORD v, bool is_bytes) {
    return is_bytes ? ((B_bytes)v)->nbytes : ((B_str)v)->nchars;
}

static unsigned char *val_bytes($WORD v, bool is_bytes) {
    return is_bytes ? ((B_bytes)v)->bytes : ((B_str)v)->bytes;
}

// A new flat value of nchars chars and nbytes bytes, and in *p its bytes
static $WORD val_unfilled(int64_t nchars, int64_t nbytes, unsigned char **p, bool is_bytes) {
    if (is_bytes) {
        B_bytes b;
        NEW_UNFILLED_BYTES(b, nbytes);
        *p = b->bytes;
        return b;
    }
    B_str s;
    NEW_UNFILLED_STR(s, nchars, nbytes);
    *p = s->bytes;
    return s;
}

// The values that a concatenation joins: parts[0] to parts[n - 1], with sep
// between each two when sep is not NULL, as join has them
struct concat_seq {
    const $WORD *parts;
    int64_t n;
    $WORD sep;
};

static int64_t seq_len(const struct concat_seq *q) {
    return q->sep == NULL || q->n == 0 ? q->n : 2 * q->n - 1;
}

static $WORD seq_at(const struct concat_seq *q, int64_t k) {
    if (q->sep == NULL)
        return q->parts[k];
    return k % 2 == 0 ? q->parts[k / 2] : q->sep;
}

// Values that a concatenation copies into one flat leaf: head, the values lo
// to hi - 1 of its sequence, which are flat and at most the copy limit long
// or empty, and tail, head and tail NULL for none. count is the number of
// them that are not empty, and one the last of those.
struct concat_run {
    $WORD head;
    $WORD tail;
    $WORD one;
    int64_t lo;
    int64_t hi;
    int64_t nbytes;
    int64_t nchars;
    int64_t count;
};

static void run_reset(struct concat_run *r) {
    memset(r, 0, sizeof *r);
}

static void run_take(struct concat_run *r, $WORD v, bool is_bytes) {
    r->nbytes += val_nbytes(v, is_bytes);
    r->nchars += val_nchars(v, is_bytes);
    r->count++;
    r->one = v;
}

// Adds v, value k of the sequence, to the end of the run, which has no tail
static void run_add(struct concat_run *r, int64_t k, $WORD v, bool is_bytes) {
    if (r->lo == r->hi)
        r->lo = k;
    r->hi = k + 1;
    run_take(r, v, is_bytes);
}

// A new flat value of the run's bytes
static $WORD run_copy(const struct concat_seq *q, const struct concat_run *r, bool is_bytes) {
    unsigned char *p;
    $WORD res = val_unfilled(r->nchars, r->nbytes, &p, is_bytes);
    if (r->head != NULL) {
        memcpy(p, val_bytes(r->head, is_bytes), val_nbytes(r->head, is_bytes));
        p += val_nbytes(r->head, is_bytes);
    }
    for (int64_t k = r->lo; k < r->hi; k++) {
        $WORD v = seq_at(q, k);
        int64_t b = val_nbytes(v, is_bytes);
        if (b > 0) {
            memcpy(p, val_bytes(v, is_bytes), b);
            p += b;
        }
    }
    if (r->tail != NULL)
        memcpy(p, val_bytes(r->tail, is_bytes), val_nbytes(r->tail, is_bytes));
    return res;
}

// The leaf of a run: its one value, or a copy of its values
static $WORD run_leaf(const struct concat_seq *q, const struct concat_run *r, bool is_bytes) {
    return r->count == 1 ? r->one : run_copy(q, r, is_bytes);
}

// A balanced tree over values added one after the other. Entry i of the
// stack is a tree over 2^level[i] of them, and the levels decrease up the
// stack, as the digits of a binary counter do.
struct concat_tree {
    $WORD v[64];
    int level[64];
    int sp;
};

static void tree_add(struct concat_tree *t, $WORD x, bool is_bytes) {
    int level = 0;
    while (t->sp > 0 && t->level[t->sp - 1] == level) {
        t->sp--;
        x = val_join(t->v[t->sp], x, is_bytes);
        level++;
    }
    t->v[t->sp] = x;
    t->level[t->sp] = level;
    t->sp++;
}

static $WORD tree_sum(struct concat_tree *t, bool is_bytes) {
    $WORD x = t->v[--t->sp];
    while (t->sp > 0) {
        t->sp--;
        x = val_join(t->v[t->sp], x, is_bytes);
    }
    return x;
}

// The first value of the sequence after value k that is not empty, or NULL
static $WORD seq_next(const struct concat_seq *q, int64_t k, int64_t len, bool is_bytes) {
    for (k++; k < len; k++) {
        $WORD v = seq_at(q, k);
        if (val_nbytes(v, is_bytes) > 0)
            return v;
    }
    return NULL;
}

// The concatenation of the sequence, which writes into none of its values.
// Empty values add nothing; a lone value that is not empty is the result
// itself; a result of at most the copy limit is one flat copy. Above it,
// neighbouring values of at most the copy limit are copied together into
// flat leaves of at most twice the copy limit, and longer values are kept,
// with a balanced tree of nodes over the leaves and the values kept. As +
// copies the edge leaf of a node with a short operand, the last leaf of a
// node, when it is short, starts the leaf of the short values after the
// node, and the first leaf ends the leaf of the short values before it when
// the two fit in the copy limit. Any two neighbouring leaves hold more than
// the copy limit together, so every node does.
static $WORD val_concat(const struct concat_seq *q, bool is_bytes) {
    int64_t len = seq_len(q);
    struct concat_run r;
    run_reset(&r);
    // The totals are checked as they grow by values of at most MAX_STR_LEN,
    // so they can't overflow before they are checked
    for (int64_t k = 0; k < len; k++) {
        $WORD v = seq_at(q, k);
        if (val_nbytes(v, is_bytes) > 0) {
            run_take(&r, v, is_bytes);
            check_result_len(r.nbytes);
        }
    }
    if (r.count == 0)
        return is_bytes ? ($WORD)&null_bytes_struct : ($WORD)null_str;
    if (r.count == 1)
        return r.one;
    if (r.nbytes <= STR_COPY_LIMIT) {
        r.lo = 0;
        r.hi = len;
        return run_copy(q, &r, is_bytes);
    }
    check_memory_limit(r.nbytes);
    struct concat_tree t;
    t.sp = 0;
    run_reset(&r);
    for (int64_t k = 0; k < len; k++) {
        $WORD v = seq_at(q, k);
        int64_t b = val_nbytes(v, is_bytes);
        if (b == 0)
            continue;
        if (b <= STR_COPY_LIMIT) {
            if (r.nbytes + b > 2 * STR_COPY_LIMIT) {
                tree_add(&t, run_leaf(q, &r, is_bytes), is_bytes);
                run_reset(&r);
            }
            run_add(&r, k, v, is_bytes);
            continue;
        }
        if (r.count > 0) {
            if (val_is_node(v, is_bytes)) {
                $WORD first = val_left(v, is_bytes);
                $WORD rest = val_right(v, is_bytes);
                if (r.nbytes + val_nbytes(first, is_bytes) <= STR_COPY_LIMIT
                    && val_nbytes(rest, is_bytes) > STR_COPY_LIMIT) {
                    r.tail = first;
                    run_take(&r, first, is_bytes);
                    v = rest;
                }
            }
            tree_add(&t, run_leaf(q, &r, is_bytes), is_bytes);
            run_reset(&r);
        }
        if (val_is_node(v, is_bytes)) {
            $WORD before = val_left(v, is_bytes);
            $WORD last = val_right(v, is_bytes);
            $WORD next = seq_next(q, k, len, is_bytes);
            if (val_nbytes(last, is_bytes) <= STR_COPY_LIMIT
                && val_nbytes(before, is_bytes) > STR_COPY_LIMIT
                && next != NULL && val_nbytes(next, is_bytes) <= STR_COPY_LIMIT) {
                tree_add(&t, before, is_bytes);
                r.head = last;
                run_take(&r, last, is_bytes);
                r.lo = r.hi = k + 1;
                continue;
            }
        }
        tree_add(&t, v, is_bytes);
    }
    if (r.count > 0)
        tree_add(&t, run_leaf(q, &r, is_bytes), is_bytes);
    return tree_sum(&t, is_bytes);
}

B_str B_str_concat(int64_t n, const B_str *parts) {
    struct concat_seq q = {(const $WORD *)parts, n, NULL};
    return val_concat(&q, false);
}

B_bytes B_bytes_concat(int64_t n, const B_bytes *parts) {
    struct concat_seq q = {(const $WORD *)parts, n, NULL};
    return val_concat(&q, true);
}

// parts[0] to parts[n - 1] with sep between each two, for join
B_str str_join(B_str sep, int64_t n, const B_str *parts) {
    struct concat_seq q = {(const $WORD *)parts, n, sep->nbytes > 0 ? sep : NULL};
    return val_concat(&q, false);
}

B_bytes bytes_join(B_bytes sep, int64_t n, const B_bytes *parts) {
    struct concat_seq q = {(const $WORD *)parts, n, sep->nbytes > 0 ? sep : NULL};
    return val_concat(&q, true);
}

// A new flat value of k copies of s, which is flat: one copy, then the
// copies so far copied again, which doubles them until the rest takes fewer
static $WORD val_copies($WORD s, int64_t k, bool is_bytes) {
    int64_t len = val_nbytes(s, is_bytes);
    int64_t nbytes = len * k;
    unsigned char *p;
    $WORD res = val_unfilled(val_nchars(s, is_bytes) * k, nbytes, &p, is_bytes);
    memcpy(p, val_bytes(s, is_bytes), len);
    int64_t done = len;
    while (done < nbytes) {
        int64_t c = done < nbytes - done ? done : nbytes - done;
        memcpy(p + done, p, c);
        done += c;
    }
    return res;
}

// The trees of q and q + 1 units, q >= 1, in *a and *b. Each node is over a
// tree of half its units, rounded up, and one of the rest, so the trees of
// each depth are of two sizes, which the nodes above share.
static void repeat_pair($WORD unit, uint64_t q, $WORD *a, $WORD *b, bool is_bytes) {
    if (q == 1) {
        *a = unit;
        *b = val_node(unit, unit, is_bytes);
        return;
    }
    $WORD h0, h1;
    repeat_pair(unit, q / 2, &h0, &h1, is_bytes);
    if (q % 2 == 0) {
        *a = val_node(h0, h0, is_bytes);
        *b = val_node(h1, h0, is_bytes);
    } else {
        *a = val_node(h1, h0, is_bytes);
        *b = val_node(h1, h1, is_bytes);
    }
}

// s repeated n times, n >= 2, for a result of more than twice the copy limit:
// a balanced tree of nodes over one shared unit, depth(s) + log2 n deep, with
// a flat leaf of the copies left over at its end. The unit is s itself when
// s is longer than the copy limit, rebuilt first when it is a node that fails
// the balance test, since a rebuild visits a shared subtree once for each
// reference; else it is as many whole copies of s as twice the copy limit
// holds.
static $WORD val_repeat($WORD s, int64_t n, bool is_bytes) {
    int64_t len = val_nbytes(s, is_bytes);
    if (n > MAX_STR_LEN / len)
        RAISE_EXC(&B_str_too_long_error);
    check_memory_limit(len * n);
    $WORD unit = s;
    uint64_t q = n;
    $WORD rest = NULL;
    if (len <= STR_COPY_LIMIT) {
        int64_t k = 2 * STR_COPY_LIMIT / len;
        unit = val_copies(s, k, is_bytes);
        q = n / k;
        if (n % k != 0)
            rest = val_copies(s, n % k, is_bytes);
    } else if (val_is_node(s, is_bytes) && !val_balanced(s, is_bytes)) {
        unit = val_rebuild(s, NULL, is_bytes);
    }
    $WORD tree, more;
    repeat_pair(unit, q, &tree, &more, is_bytes);
    if (rest != NULL)
        return val_join(tree, rest, is_bytes);
    if (val_depth(tree, is_bytes) >= STR_DEPTH_CAP)
        return val_rebuild(tree, NULL, is_bytes);
    return tree;
}

B_str str_repeat(B_str s, int64_t n) {
    return val_repeat(s, n, false);
}

B_bytes bytes_repeat(B_bytes s, int64_t n) {
    return val_repeat(s, n, true);
}

// Build the final pointer-free buffer directly: its data starts header bytes
// into it, behind the header of a block for a bytes, and at its start for a
// bytearray. Collections supply an initial capacity; the iterator determines
// the length. Unknown or underestimated sizes grow geometrically, without
// retaining the boxed inputs in a temporary list.
struct bytes_buffer {
    unsigned char *base;
    unsigned char *data;
    int64_t length;
    int64_t capacity;
};

static void bytes_buffer_resize(struct bytes_buffer *b, int64_t header, int64_t capacity) {
    unsigned char *base = acton_realloc_atomic(b->base, header + capacity);
    if (base == NULL && header + capacity > 0)
        RAISE_EXC(&B_str_allocation_failed_error);
    b->base = base;
    b->data = base + header;
    b->capacity = capacity;
}

static struct bytes_buffer bytes_from_iter(B_Iterable wit, $WORD iterable, int64_t header) {
    struct bytes_buffer b = {NULL, NULL, 0, 0};
    if (!wit || !iterable) {
        bytes_buffer_resize(&b, header, 0);
        return b;
    }

    if ($ISINSTANCE0(iterable, B_array) &&
        ((B_array)iterable)->kind == B_ARRAY_INT) {
        B_array ar = (B_array)iterable;
        check_result_len(ar->length);
        bytes_buffer_resize(&b, header, ar->length);
        b.length = ar->length;
        int64_t *values = ar->data;
        for (int64_t i = 0; i < b.length; i++) {
            int64_t n = values[i];
            if (n < 0 || n > 255)
                RAISE_EXC(&B_str_invalid_bytes_value_error);
            b.data[i] = (unsigned char)n;
        }
        return b;
    }

    if ($ISINSTANCE0(wit, B_Collection)) {
        B_Collection collection = (B_Collection)wit;
        int64_t capacity = collection->$class->__len__(collection, iterable);
        if (capacity < 0)
            RAISE_EXC(&B_str_negative_collection_length_error);
        check_result_len(capacity);
        bytes_buffer_resize(&b, header, capacity);
    }

    B_Iterator it = wit->$class->__iter__(wit, iterable);
    $WORD value;
    while (it->$class->__next__(it, &value)) {
        int64_t n = fromB_int((B_int)value);
        if (n < 0 || n > 255)
            RAISE_EXC(&B_str_invalid_bytes_value_error);
        if (b.length == MAX_STR_LEN)
            RAISE_EXC(&B_str_too_long_error);
        if (b.length == b.capacity) {
            int64_t capacity = b.capacity == 0 ? 16 :
                b.capacity > MAX_STR_LEN / 2 ? MAX_STR_LEN : b.capacity * 2;
            bytes_buffer_resize(&b, header, capacity);
        }
        b.data[b.length++] = (unsigned char)n;
    }
    if (b.base == NULL)
        bytes_buffer_resize(&b, header, 0);
    return b;
}

// A new bytes of the values of iterable, a block that bytes_from_iter fills
static B_bytes bytes_new_from_iter(B_Iterable wit, $WORD iterable) {
    struct bytes_buffer b = bytes_from_iter(wit, iterable, BLOCK_HEADER);
    B_bytes res = (B_bytes)b.base;
    res->$class = &B_bytesG_methods;
    res->nbytes = b.length;
    res->bytes = b.data;
    return res;
}

// Conversion to and from C strings

static B_str str_from_c(const char *str, int64_t nbytes, bool copy) {
    if (nbytes == 0)
        return null_str;
    if (nbytes == 1 && (unsigned char)str[0] < ASCII_CHAR_TABLE_SIZE)
        return &ascii_char_strs[(unsigned char)str[0]];

    int64_t nchars = zig_str_utf8_chars((const unsigned char *)str, nbytes);
    if (nchars < 0)
        RAISE_EXC(&B_str_invalid_utf8_error);
    B_str res;
    if (copy) {
        NEW_UNFILLED_STR(res, nchars, nbytes);
        memcpy(res->bytes, str, nbytes);
    } else {
        // A borrowed header points only into permanent storage, so it holds
        // nothing that the collector follows
        res = acton_new(sizeof(struct B_str), &B_strG_methods, GC_I_PTRFREE);
        res->nbytes = nbytes;
        res->nchars = nchars;
        res->bytes = (unsigned char *)str;
        res->base = NULL;
    }
    return res;
}

// res, a value of str.c's own whose first nbytes bytes of data hold UTF-8
// text, made the str of that text; the shared values for "" and one ASCII
// char instead of res, as str_from_c gives them. Raises ValueError for
// invalid UTF-8.
static B_str str_filled(B_str res, int64_t nbytes) {
    if (nbytes == 0)
        return null_str;
    if (nbytes == 1 && res->bytes[0] < ASCII_CHAR_TABLE_SIZE)
        return &ascii_char_strs[res->bytes[0]];
    int64_t nchars = zig_str_utf8_chars(res->bytes, nbytes);
    if (nchars < 0)
        RAISE_EXC(&B_str_invalid_utf8_error);
    res->nbytes = nbytes;
    res->nchars = nchars;
    return res;
}

B_str actStrFromCString(const char *str) {
    return actStrFromCStringLength(str, strlen(str));
}

B_str actStrFromCStringCopy(const char *str) {
    return actStrFromCStringLengthCopy(str, strlen(str));
}

B_str actStrFromCStringLength(const char *str, int64_t nbytes) {
    return str_from_c(str, nbytes, false);
}

B_str actStrFromCStringLengthCopy(const char *str, int64_t nbytes) {
    return str_from_c(str, nbytes, true);
}

// Copies the bytes of s to dst and returns true, or returns false at the
// first leaf that holds a NUL. Out of line, as is actStrCopyTo, since the
// caller allocates dst.
static __attribute__((noinline)) bool str_copy_no_nul(unsigned char *dst, B_str s) {
    act_chunks it;
    actStrChunks(&it, s);
    const unsigned char *p;
    int64_t n;
    while (actChunkNext(&it, &p, &n)) {
        if (memchr(p, 0, n))
            return false;
        memcpy(dst, p, n);
        dst += n;
    }
    return true;
}

const char *actStrToCString(B_str s, B_ValueError nul_error) {
    char *res = (char *)alloc_data(s->nbytes + 1);
    if (!str_copy_no_nul((unsigned char *)res, s)) {
        if (nul_error == NULL)
            return NULL;
        RAISE_EXC(nul_error);
    }
    res[s->nbytes] = '\0';
    return res;
}

// #bytes in UTF-8 to represent codepoint cp
static int byte_length(unsigned int cp) {
    if (cp < 0x80)
        return 1;
    else if (cp < 0x800)
        return 2;
    else if (cp < 0x10000)
        return 3;
    else
        return 4;
}

// #bytes in UTF-8 for char starting with byte c
static int byte_length2(unsigned char c) {
    if (c < 0x80)
        return 1;
    else if (c < 0xe0)
        return 2;
    else if (c < 0xf0)
        return 3;
    else
        return 4;
}

// Find char position in text from byte position.
// Assume that i is first byte of a char in text.
int64_t $char_no(B_str text, int64_t i) {
    if (text->nbytes == text->nchars) // ASCII string
        return i;
    return zig_str_char_starts(text->bytes, i);
}

// The char n chars after p in s, or before p if n is negative. p is the start
// of a char in s or the end of s, and so is the result.
static unsigned char *skip_chars(B_str s, unsigned char *p, int64_t n) {
    if (s->nchars == s->nbytes) // ASCII string
        return p + n;
    if (n < 0) {
        for (int64_t i = 0; i < -n; i++) {
            p--;
            while (*p >> 6 == 2) p--;
        }
        return p;
    }
    // A walk of a few chars costs less than a call to the vector loop
    if (n < 8) {
        for (int64_t i = 0; i < n; i++)
            p += byte_length2(*p);
        return p;
    }
    return p + zig_str_skip_chars(p, s->bytes + s->nbytes - p, n);
}


// The offset in s of char i, 0 <= i <= s->nchars: in a node, after a
// descent by the children's char counts to the leaf that holds it
static int64_t str_char_offset(B_str s, int64_t i) {
    int64_t off = 0;
    while (s->bytes == NULL) {
        B_strN n = (B_strN)s;
        if (i < n->left->nchars) {
            s = n->left;
        } else {
            i -= n->left->nchars;
            off += n->left->nbytes;
            s = n->right;
        }
    }
    return off + (skip_chars(s, s->bytes, i) - s->bytes);
}

// Find byte position in text from char position.
// Assume i is a valid char index in text
int64_t $byte_no(B_str text, int64_t i) {
    return skip_chars(text, text->bytes, i) - text->bytes;
}

// Constant messages, so that a raise allocates no message. They are ASCII,
// so nchars is nbytes.
static const char str_index_text[] = "index outside str";
static const struct B_str str_index_msg = {&B_strG_methods, sizeof str_index_text - 1, sizeof str_index_text - 1, (unsigned char *)str_index_text};

void str_raise_index_error(int64_t i) {
    RAISE(B_IndexError, i, (B_str)&str_index_msg);
    __builtin_unreachable();
}

void str_raise_key_error(B_Show show, $WORD key, const char *message) {
    RAISE(B_KeyError, show, key, actStrFromCString(message));
    __builtin_unreachable();
}

// Builds a new one-char string starting at p.
static B_str mk_char(unsigned char *p) {
    unsigned char c = *p;
    if (c < ASCII_CHAR_TABLE_SIZE)
        return &ascii_char_strs[c];

    B_str res;
    NEW_UNFILLED_STR(res,1,byte_length2(*p));
    for (int64_t i=0; i<res->nbytes; i++)
        res->bytes[i] = p[i];
    return res;
}

struct byte_counts {
    int64_t printable, squotes, dquotes, escaped, non_printable, non_ascii, braces;
};


struct byte_counts byte_count(unsigned char *s, int64_t len) {
   struct byte_counts res = {0,0,0,0,0,0,0};
    unsigned char c;
    for (int64_t i=0; i<len; i++) {
        c = s[i];
        if (c=='\\' || c=='\n' || c=='\t' || c=='\r')
            res.escaped++;
        else if (c < 32 || c == 127)
            res.non_printable++;
        else if (c=='\'')
            res.squotes++;
        else if (c=='"')
            res.dquotes++;
        else if (c=='{' || c=='}')
            res.braces++;
        else if (c<127)
            res.printable++;
        else
            res.non_ascii++;
    }
    return res;
}

void escape_str(unsigned char *out, unsigned char *in, int64_t outlen, int64_t inlen, int max_esc, bool esc_squote, bool esc_dquote, bool esc_braces, bool esc_triple_dquote) {
    unsigned char *hexdigits = (unsigned char *)"0123456789abcdef";
    unsigned char *p = out;
    for (int64_t i=0; i<inlen; i++) {
        unsigned char c = in[i];

        // Handle """ sequences if requested
        if (esc_triple_dquote && i + 2 < inlen && c == '"' && in[i+1] == '"' && in[i+2] == '"') {
            // Escape all three quotes: """ -> \"\"\"
            *p = '\\'; p++;
            *p = '"'; p++;
            *p = '\\'; p++;
            *p = '"'; p++;
            *p = '\\'; p++;
            *p = '"'; p++;
            i += 2;  // Skip the other two quotes
            continue;
        }

        if ((c < 32 && c != '\t' && c != '\r' && c != '\n') || ( c > 126 && c <= max_esc)) {
            *p = '\\'; p++;
            *p = 'x'; p++;
            *p = hexdigits[c >> 4]; p++;
            *p = hexdigits[c & 0xf]; p++;
        } else {
            switch (c) {
            case '\\':
                *p = '\\'; p++;
                *p = '\\'; p++;
                break;
            case '\'':
                if (esc_squote) {
                    *p = '\\'; p++;
                }
                *p = '\''; p++;
                break;
            case '"':
                if (esc_dquote) {
                    *p = '\\'; p++;
                }
                *p = '"'; p++;
                break;
            case '{':
                if (esc_braces) {
                    *p = '{'; p++;
                }
                *p = '{'; p++;
                break;
            case '}':
                if (esc_braces) {
                    *p = '}'; p++;
                }
                *p = '}'; p++;
                break;
            case '\t':
                *p = '\\'; p++;
                *p = 't'; p++;
                break;
            case '\n':
                *p = '\\'; p++;
                *p = 'n'; p++;
                break;
            case '\r':
                *p = '\\'; p++;
                *p = 'r'; p++;
                break;
            default:
                *p = c; p++;
            }
        }
    }
}



// General methods //////////////////////////////////////////////////////////////

// str(x) of a str x: x itself when it is a block or its bytes lie in
// permanent storage; else, for a node or a view of a block, a copy into a
// block of its own, which keeps no other value's bytes alive
B_str B_str_from_str(B_str res) {
    if (res->bytes == NULL)
        return actStrFlatten(res);
    if (str_block(res) == res || res->base == NULL)
        return res;
    B_str copy;
    NEW_UNFILLED_STR(copy, res->nchars, res->nbytes);
    memcpy(copy->bytes, res->bytes, res->nbytes);
    return copy;
}

B_str B_strG_new(B_Show witness, $WORD s) {
    return B_str_from_str(s == B_None ? B_None_str : witness->$class->__str__(witness, s));
}

B_NoneType B_strD___init__(B_str self, B_Show witness, $WORD s) {
    B_str res = actStrFlat(s == B_None ? B_None_str : witness->$class->__str__(witness, s));
    self->nchars = res->nchars;
    self->nbytes = res->nbytes;
    self->bytes = res->bytes;
    self->base = str_block(res);
    return B_None;
}

bool B_str_bool(B_str s) {
    return s->nchars > 0;
};

B_str B_str_str(B_str s) {
    return s;
}


B_str B_str_repr(B_str s) {
    s = actStrFlat(s);
    struct byte_counts bs = byte_count(s->bytes, s->nbytes);
    // We aim to produce a simple, readable representation of the string
    // - Default to single quotes unless string contains single quotes
    // - Use double quotes if string contains single quotes
    // - Use triple quotes (""") if both quote types are present
    // - If """ appears in the content, escape it as \"\"\"

    bool use_triple_quotes = (bs.dquotes > 0 && bs.squotes > 0); // Use triple quotes if both types are present
    bool use_double_quotes = false;  // Default to single quotes

    if (use_triple_quotes) {
        // Always use """ for triple quotes
        use_double_quotes = true;
    } else {
        // Simple case: use single quotes unless string contains single quotes
        use_double_quotes = (bs.squotes > 0);
    }

    int quotes_per_side = use_triple_quotes ? 3 : 1;
    int quote_bytes = quotes_per_side * 2;

    // Count how many """ sequences need escaping (only relevant if using """ delimiters)
    int64_t escape_triple_bytes = 0;
    if (use_triple_quotes) {
        unsigned char *p = s->bytes;
        for (int64_t i = 0; i + 2 < s->nbytes; i++) {
            if (p[i] == '"' && p[i + 1] == '"' && p[i + 2] == '"') {
                escape_triple_bytes += 3;  // Each quote needs a backslash: """ -> \"\"\"
                i += 2;
            }
        }
    }

    int64_t newbytes = (int64_t)quote_bytes + bs.escaped + 3 * (int64_t)bs.non_printable + bs.braces + escape_triple_bytes;
    check_result_len(s->nbytes + newbytes);

    B_str res;
    NEW_UNFILLED_STR(res, s->nchars + newbytes, s->nbytes + newbytes);

    char quote_char = use_double_quotes ? '"' : '\'';

    // Add opening quotes
    for (int i = 0; i < quotes_per_side; i++)
        res->bytes[i] = quote_char;

    escape_str(res->bytes + quotes_per_side, s->bytes, res->nbytes - quote_bytes, s->nbytes, 127, false, false, true, use_triple_quotes);

    // Add closing quotes
    for (int i = 0; i < quotes_per_side; i++)
        res->bytes[res->nbytes - quotes_per_side + i] = quote_char;

    return res;
}

void B_strD___serialize__(B_str str,$Serial$state state) {
    // The row format has a 0 byte after the data; $add_header zeroes the row
    int64_t nWords = str->nbytes/sizeof($WORD) + 1;
    $ROW row = $add_header(STR_ID,2+nWords,state);
    int64_t nbytes = str->nbytes;                      // We could pack nbytes and nchars in one $WORD,
    memcpy(row->blob,&nbytes,sizeof($WORD));            // but we should think of a better, general approach.
    int64_t nchars = str->nchars;
    memcpy(row->blob+1,&nchars,sizeof($WORD));
    actStrCopyTo((unsigned char *)(row->blob+2), str);
}

B_str B_strD___deserialize__(B_str self, $Serial$state state) {
    $ROW this = state->row;
    state->row =this->next;
    state->row_no++;
    int64_t nbytes;
    memcpy(&nbytes,this->blob,sizeof($WORD));
    int64_t nchars;
    memcpy(&nchars,this->blob+1,sizeof($WORD));
    B_str res;
    NEW_UNFILLED_STR(res, nchars, nbytes);
    memcpy(res->bytes,this->blob+2,nbytes);
    return res;
}


// str-specific methods ////////////////////////////////////////////////////////

B_bytes B_strD_encode(B_str s) {
    B_bytes res;
    NEW_UNFILLED_BYTES(res,s->nbytes);
    actStrCopyTo(res->bytes, s);
    return res;
}

// Joining needs two passes over its input: one to size the result and one to
// fill it.  General iterables therefore have to be materialized.  A builtin
// list, or an ilist whose elements lie in one array, already provides stable
// contiguous storage for both passes, so borrowing it avoids constructing an
// identical temporary list.
B_list_base str_join_parts(B_Iterable wit, $WORD iter) {
    if (iter && wit == (B_Iterable)B_CollectionD_SequenceD_listG_witness)
        return (B_list_base)iter;
    if (iter && wit == (B_Iterable)B_CollectionD_ISequenceD_ilistG_witness)
        return (B_list_base)B_ilist_contiguous(iter);

    B_CollectionD_SequenceD_list list_wit = B_CollectionD_SequenceD_listG_witness;
    return (B_list_base)list_wit->$class->__fromiter__(list_wit, wit, iter);
}



// Protocol methods; string implementations /////////////////////////////////////////////////////////////////////////////
/*
   Note: We make str instances for Indexed and Sliceable even though these protocols
   include mutating methods.
*/

// B_Ord ///////////////////////////////////////////////////////////////////////////////////////////////


// TODO: We should consider how to normalize strings before comparisons


// The comparisons below do lexicographic byte-wise comparisons.
// Thus they do not in general reflect locale-dependent order conventions.

int B_str_compare(B_str a, B_str b) {
    if (a->bytes == NULL || b->bytes == NULL) {
        act_chunks ia, ib;
        actStrChunks(&ia, a);
        actStrChunks(&ib, b);
        return chunks_compare(&ia, &ib);
    }
    int64_t size = a->nbytes < b->nbytes ? a->nbytes : b->nbytes;
    int order = memcmp(a->bytes, b->bytes, size);
    return order != 0 ? order : (a->nbytes > b->nbytes) - (a->nbytes < b->nbytes);
}

bool B_OrdD_strD___eq__ (B_OrdD_str wit, B_str a, B_str b) {
    return B_str_eq(a, b);
}

bool B_OrdD_strD___ne__ (B_OrdD_str wit, B_str a, B_str b) {
    return !B_str_eq(a, b);
}

bool B_OrdD_strD___lt__(B_OrdD_str wit, B_str a, B_str b) {
    return B_str_compare(a, b) < 0;
}

bool B_OrdD_strD___le__(B_OrdD_str wit, B_str a, B_str b) {
    return B_str_compare(a, b) <= 0;
}

bool B_OrdD_strD___gt__(B_OrdD_str wit, B_str a, B_str b) {
    return B_str_compare(a, b) > 0;
}

bool B_OrdD_strD___ge__(B_OrdD_str wit, B_str a, B_str b) {
    return B_str_compare(a, b) >= 0;
}

// B_Hashable ///////////////////////////////////////////////////////////////////////////////////

B_NoneType B_HashableD_strD_hash(B_HashableD_str wit, B_str a, B_hasher h) {
    return B_str_hash(a, h);
}

// A node's runs, one after the other, give the hash of the flat value
B_NoneType B_str_hash(B_str a, B_hasher h) {
    if (a->bytes != NULL) {
        zig_hash_wyhash_update(h->_hasher, a->bytes, a->nbytes);
        return B_None;
    }
    act_chunks it;
    actStrChunks(&it, a);
    const unsigned char *p;
    int64_t n;
    while (actChunkNext(&it, &p, &n))
        zig_hash_wyhash_update(h->_hasher, p, n);
    return B_None;
}
// B_Times /////////////////////////////////////////////////////////////////////////////////////////////

B_str B_TimesD_strD___add__ (B_TimesD_str wit, B_str s, B_str t) {
    return B_str_add(s, t);
}

// s + t, which writes into neither of them. The first rule that applies gives
// the result:
// - an empty operand adds nothing, and the result is the other operand;
// - a result of at most the copy limit is one flat copy;
// - a short t and the last leaf of s, s itself or the right child of a node,
//   when that is short too, are copied into one flat leaf;
// - a short s and the first leaf of t, the left child of a node, when the
//   two fit in the copy limit, are copied into one flat leaf;
// - else a node over s and t, rebuilt when it is too deep.
// No + copies more than twice the copy limit, nor an operand longer than it.
B_str B_str_add(B_str s, B_str t) {
    if (s->nbytes == 0)
        return t;
    if (t->nbytes == 0)
        return s;
    int64_t nbytes = s->nbytes + t->nbytes;
    check_result_len(nbytes);
    if (nbytes <= STR_COPY_LIMIT)
        return str_concat_copy(s, t);
    check_memory_limit(nbytes);
    if (t->bytes != NULL && t->nbytes <= STR_COPY_LIMIT) {
        if (s->bytes != NULL) {
            if (s->nbytes <= STR_COPY_LIMIT)
                return str_concat_copy(s, t);
        } else {
            B_strN n = (B_strN)s;
            if (n->right->bytes != NULL && n->right->nbytes <= STR_COPY_LIMIT)
                return str_node(n->left, str_concat_copy(n->right, t));
        }
    }
    if (s->bytes != NULL && s->nbytes <= STR_COPY_LIMIT && t->bytes == NULL) {
        B_strN n = (B_strN)t;
        if (n->left->bytes != NULL && s->nbytes + n->left->nbytes <= STR_COPY_LIMIT)
            return str_node(str_concat_copy(s, n->left), n->right);
    }
    return val_join(s, t, false);
}

B_str B_TimesD_strD___zero__(B_TimesD_str wit) {
    return B_str_zero();
}

B_str B_str_zero(void) {
    return null_str;
}

B_str B_TimesD_strD___mul__(B_TimesD_str wit, B_str a, B_int n) {
    return B_str_mul(a, n->val);
}

// Collection ///////////////////////////////////////////////////////////////////////////////////////


B_str B_ContainerD_strD___fromiter__(B_ContainerD_str wit, B_Iterable wit2, $WORD iter) {
    return B_str_fromiter(wit2, iter);
}

B_str B_str_fromiter(B_Iterable wit2, $WORD iter) {
    return B_strD_join(null_str,wit2,iter);
}

int64_t B_ContainerD_strD___len__ (B_ContainerD_str wit, B_str s){
    return (int64_t)s->nchars;
}

// B_Container ///////////////////////////////////////////////////////////////////////////


bool B_ContainerD_strD___contains__(B_ContainerD_str wit, B_str s, B_str sub) {
    return B_str_contains(s, sub);
}

bool B_ContainerD_strD___containsnot__(B_ContainerD_str wit, B_str s, B_str sub) {
    return !B_str_contains(s, sub);
}

// Iterable ///////////////////////////////////////////////////////////////////////////

// first define Iterator class

B_NoneType B_IteratorD_strD_init(B_IteratorD_str self, B_str str) {
    self->src = str;
    self->nxt = 0;
    self->leaf_end = 0;
    self->base = 0;
    return B_None;
}

// An iterator of the class kind, which the collector marks by src
B_IteratorD_str B_IteratorD_strG_new(B_str str) {
    B_IteratorD_str it = acton_new(sizeof(struct B_IteratorD_str), &B_IteratorD_strG_methods, ACTON_GC_CLASS_KIND);
    B_IteratorD_strD_init(it, str);
    return it;
}

B_Iterator B_str_iter_init(B_IteratorD_str iter, B_str src) {
    iter->$class = &B_IteratorD_strG_methods;
    B_IteratorD_strD_init(iter, src);
    return (B_Iterator)iter;
}

void B_IteratorD_strD_serialize(B_IteratorD_str self,$Serial$state state) {
    $step_serialize(self->src,state);
    $step_serialize(toB_int(self->nxt),state);
}


B_IteratorD_str B_IteratorD_str$_deserialize(B_IteratorD_str res, $Serial$state state) {
    if (!res) {
        res = acton_new(sizeof(struct B_IteratorD_str), &B_IteratorD_strG_methods, ACTON_GC_CLASS_KIND);
        $DREGISTER(res, state);
    }
    ACTON_STORE(res, res->src, (B_str)$step_deserialize(state));
    res->nxt = fromB_int((B_int)$step_deserialize(state));
    res->leaf_end = 0;
    res->base = 0;
    return res;
}

bool B_IteratorD_strD_bool(B_IteratorD_str self) {
    return true;
}

B_str B_IteratorD_strD_str(B_IteratorD_str self) {
    return $FORMAT("<str iterator object at %p>", self);
}
// Whether src has a byte at offset nxt, and if so, the leaf that holds it set
// in leaf_end and base
static bool str_iter_leaf(B_IteratorD_str self, int64_t nxt) {
    B_str src = self->src;
    if (nxt >= src->nbytes)
        return false;
    int64_t start = 0;
    B_str leaf = src->bytes != NULL ? src : str_leaf_at(src, nxt, &start);
    self->leaf_end = start + leaf->nbytes;
    self->base = (uintptr_t)leaf->bytes - (uintptr_t)start;
    return true;
}

// The leaf that holds the next char is found when nxt reaches the end of the
// leaf before it; a leaf holds whole chars.
static bool B_IteratorD_strD_next(B_IteratorD_str self, $WORD *out) {
    int64_t nxt = self->nxt;
    if (nxt >= self->leaf_end && !str_iter_leaf(self, nxt))
        return false;
    unsigned char *p = (unsigned char *)(self->base + (uintptr_t)nxt);
    B_str res;
    if (*p < ASCII_CHAR_TABLE_SIZE) {
        self->nxt = nxt + 1;
        res = &ascii_char_strs[*p];
    } else {
        self->nxt = nxt + byte_length2(*p);
        res = mk_char(p);
    }
    *out = (B_value)res;
    return true;
}


struct B_IteratorD_strG_class B_IteratorD_strG_methods = {"B_IteratorD_str",0,UNASSIGNED,($SuperG_class)&B_IteratorG_methods, B_IteratorD_strD_init,
                                                    B_IteratorD_strD_serialize, B_IteratorD_str$_deserialize,
                                                    B_IteratorD_strD_next
};

// now, define __iter__

B_Iterator B_ContainerD_strD___iter__(B_ContainerD_str wit, B_str s) {
    return B_str_iter(s);
}

B_Iterator B_str_iter(B_str s) {
    return (B_Iterator)B_IteratorD_strG_new(s);
}


// IIndexed //////////////////////////////////////////////////////////////////////////

B_str B_ISliceableD_strD___getitem__ (B_ISliceableD_str wit, B_str s, B_int i) {
    return B_str_getitem(s, i->val);
}

// ISliceable /////////////////////////////////////////////////////////////////////////////////////

B_str B_ISliceableD_strD___getslice__(B_ISliceableD_str wit, B_str s, B_slice slc) {
    return B_str_getslice(s, slc);
}

// End of str implementation ////////////////////////////////////////////////////

// bytearray implementation //////////////////////////////////////////////////////////////////////////////

// Conversion to and from C strings

B_bytearray toB_bytearray(char *str) {
    B_bytearray res;
    int64_t len = strlen(str);
    NEW_UNFILLED_BYTEARRAY(res,len);
    memcpy(res->str,str,len);
    return res;
}


B_bytearray to$bytearrayD_len(char *str, int64_t len) {
    B_bytearray res;
    NEW_UNFILLED_BYTEARRAY(res, len);
    memcpy(res->str, str, len);
    return res;
}

B_bytearray actBytearrayFromCString(char *str) {
    B_bytearray res;
    int64_t len = strlen(str);
    NEW_UNFILLED_BYTEARRAY(res,len);
    memcpy(res->str,str,len);
    return res;
}

B_bytearray actBytearrayFromCStringNoCopy(char *str) {
    B_bytearray res = acton_new(sizeof(struct B_bytearray), &B_bytearrayG_methods,
                                ACTON_GC_KIND(struct B_bytearray, B_bytearrayG_GCFIELDS));
    res->nbytes = strlen(str);
    res->str = (unsigned char*)str;
    return res;
}

B_bytearray actBytearrayFromCStringLength(char *str, int64_t len) {
    B_bytearray res;
    NEW_UNFILLED_BYTEARRAY(res, len);
    memcpy(res->str, str, len);
    return res;
}

B_bytearray actBytearrayFromCStringLengthNoCopy(char *str, int64_t length) {
    B_bytearray res = acton_new(sizeof(struct B_bytearray), &B_bytearrayG_methods,
                                ACTON_GC_KIND(struct B_bytearray, B_bytearrayG_GCFIELDS));
    res->nbytes = length;
    res->str = (unsigned char*)str;
    return res;
}

unsigned char *fromB_bytearray(B_bytearray b) {
    return b->str;
}

// Auxiliaries

static void expand_bytearray(B_bytearray b, int64_t n) {
    int64_t needed = (int64_t)b->nbytes + n;
    if (b->capacity >= needed)
        return;
    check_result_len(needed);
    int64_t newcapacity = b->capacity == 0 ? 1 : b->capacity;
    while (newcapacity < needed)
        newcapacity <<= 1;
    // Doubling can pass the limit on lengths
    if (newcapacity > MAX_STR_LEN)
        newcapacity = MAX_STR_LEN;
    unsigned char *newstr = acton_realloc_atomic(b->str, newcapacity);
    if (newstr == NULL) {
        RAISE_EXC(&B_str_allocation_failed_error);
    }
    b->str = newstr;
    ACTON_WBAR(b, &b->str, newstr);
    b->capacity = newcapacity;
}

static B_bytearray B_bytearrayD_copy(B_bytearray s) {
    B_bytearray res;
    NEW_UNFILLED_BYTEARRAY(res,s->nbytes);
    res->nbytes = s->nbytes;
    memcpy(res->str,s->str,s->nbytes);
    return res;
}


// General methods

B_bytearray B_bytearrayG_new(B_bytes b) {
    return $NEW(B_bytearray, b);
}

B_NoneType B_bytearrayD___init__(B_bytearray self, B_bytes b) {
    int64_t len = b->nbytes;
    self->nbytes = len;
    self->capacity = len;
    self->str = alloc_data(len);
    actBytesCopyTo(self->str, b);
    return B_None;
}

bool B_bytearray_bool(B_bytearray s) {
    return s->nbytes > 0;
};

B_str B_bytearray_str(B_bytearray s) {
    struct byte_counts bs = byte_count(s->str, s->nbytes);
    bool use_single_quotes = !(bs.dquotes==0 && bs.squotes>0);
    int64_t escaped_quotes = use_single_quotes ? bs.squotes : bs.dquotes;
    int64_t nbytes = (int64_t)s->nbytes + 14 + bs.escaped + 3 * (int64_t)bs.non_printable + escaped_quotes + 3 * (int64_t)bs.non_ascii;
    check_result_len(nbytes);
    B_str res;
    NEW_UNFILLED_STR(res, nbytes, nbytes);
    escape_str(res->bytes+12,s->str,res->nbytes-12,s->nbytes,255,use_single_quotes,!use_single_quotes,false,false);
    if (use_single_quotes) {
        res->bytes[11] = '\'';
        res->bytes[res->nbytes-2] = '\'';
    } else {
        res->bytes[11] = '"';
        res->bytes[res->nbytes-2] = '"';
    }
    memcpy(res->bytes, "bytearray(b",11);
    res->bytes[res->nbytes-1] = ')';
    return res;
}

B_str B_bytearray_repr(B_bytearray s) {
    return B_bytearray_str(s);
}

void B_bytearrayD___serialize__(B_bytearray str,$Serial$state state) {
    int64_t nWords = (str->nbytes + sizeof($WORD) - 1)/sizeof($WORD); // # $WORDS needed to store str->str
    $ROW row = $add_header(BYTEARRAY_ID,1+nWords,state);
    int64_t nbytes = str->nbytes;
    memcpy(row->blob,&nbytes,sizeof($WORD));
    memcpy(row->blob+1,str->str,nbytes);
}

B_bytearray B_bytearrayD___deserialize__(B_bytearray res, $Serial$state state) {
    $ROW this = state->row;
    state->row =this->next;
    state->row_no++;
    if(!res)
        res = acton_new(sizeof(struct B_bytearray), &B_bytearrayG_methods,
                        ACTON_GC_KIND(struct B_bytearray, B_bytearrayG_GCFIELDS));
    else
        res->$class = &B_bytearrayG_methods;
    int64_t nbytes;
    memcpy(&nbytes,this->blob,sizeof($WORD));
    res->nbytes = nbytes;
    res->capacity = nbytes;
    // The --db restore fills a bytearray that an earlier pass allocated
    ACTON_STORE(res, res->str, alloc_data(nbytes));
    memcpy(res->str,this->blob+1,nbytes);
    return res;
}

// bytearray methods

B_str B_bytearrayD_decode(B_bytearray s) {
    return actStrFromCStringLengthCopy((const char *)s->str, s->nbytes);
}

// Ord


bool B_OrdD_bytearrayD___eq__(B_OrdD_bytearray wit, B_bytearray a, B_bytearray b) {
    return B_bytearray_eq(a, b);
}

bool B_bytearray_eq(B_bytearray a, B_bytearray b) {
    if (a == b)
        return true;
    return a->nbytes == b->nbytes && memcmp(a->str,b->str,a->nbytes)==0;
}

bool B_OrdD_bytearrayD___ne__(B_OrdD_bytearray wit, B_bytearray a, B_bytearray b) {
    return !B_bytearray_eq(a, b);
}

bool B_OrdD_bytearrayD___lt__(B_OrdD_bytearray wit, B_bytearray a, B_bytearray b) {
    return B_bytearray_lt(a, b);
}

bool B_bytearray_lt(B_bytearray a, B_bytearray b) {
    int64_t minl = a->nbytes<b->nbytes ? a->nbytes : b->nbytes;
    int c = memcmp(a->str,b->str,minl);
    return c<0 || (c==0 && a->nbytes<b->nbytes);
}

bool B_OrdD_bytearrayD___le__(B_OrdD_bytearray wit, B_bytearray a, B_bytearray b) {
    return !B_bytearray_lt(b, a);
}

bool B_OrdD_bytearrayD___gt__(B_OrdD_bytearray wit, B_bytearray a, B_bytearray b) {
    return B_bytearray_lt(b, a);
}

bool B_OrdD_bytearrayD___ge__(B_OrdD_bytearray wit, B_bytearray a, B_bytearray b) {
    return !B_bytearray_lt(a, b);
}

// Container

// Iterable
static bool B_IteratorD_bytearrayD_next(B_IteratorD_bytearray self, $WORD *out) {
    if (self->nxt >= self->src->nbytes)
        return false;
    *out = (B_value)toB_int(self->src->str[self->nxt++]);
    return true;
}

B_NoneType B_IteratorD_bytearrayD_init(B_IteratorD_bytearray self, B_bytearray b) {
    self->src = b;
    self->nxt = 0;
    return B_None;
}

B_Iterator B_bytearray_iter_init(B_IteratorD_bytearray iter, B_bytearray src) {
    iter->$class = &B_IteratorD_bytearrayG_methods;
    B_IteratorD_bytearrayD_init(iter, src);
    return (B_Iterator)iter;
}

bool B_IteratorD_bytearrayD_bool(B_IteratorD_bytearray self) {
    return true;
}

B_str B_IteratorD_bytearrayD_str(B_IteratorD_bytearray self) {
    return $FORMAT("<bytearray iterator object at %p>", self);
}

void B_IteratorD_bytearrayD_serialize(B_IteratorD_bytearray self,$Serial$state state) {
    $step_serialize(self->src,state);
    $step_serialize(toB_int(self->nxt),state);
}

B_IteratorD_bytearray B_IteratorD_bytearray$_deserialize(B_IteratorD_bytearray res, $Serial$state state) {
    if(!res)
        res = $DNEW(B_IteratorD_bytearray,state);
    ACTON_STORE(res, res->src, (B_bytearray)$step_deserialize(state));
    res->nxt = fromB_int((B_int)$step_deserialize(state));
    return res;
}

struct B_IteratorD_bytearrayG_class B_IteratorD_bytearrayG_methods = {
    "",
    0,
    UNASSIGNED,
    ($SuperG_class)&B_IteratorG_methods,
    B_IteratorD_bytearrayD_init,
    B_IteratorD_bytearrayD_serialize,
    B_IteratorD_bytearray$_deserialize,
    B_IteratorD_bytearrayD_next
};

bool B_ContainerD_bytearrayD___contains__(B_ContainerD_bytearray wit, B_bytearray self, B_int n) {
    return B_bytearray_contains(self, n->val);
}

bool B_bytearray_contains(B_bytearray self, int64_t n) {
    return n >= 0 && n <= 255 && memchr(self->str, (int)n, self->nbytes) != NULL;
}

bool B_ContainerD_bytearrayD___containsnot__(B_ContainerD_bytearray wit, B_bytearray self, B_int n) {
    return !B_bytearray_contains(self, n->val);
}

// Sequence

static const char bytearray_getitem_text[] = "getitem: index outside bytearray";
static const struct B_str bytearray_getitem_msg = {&B_strG_methods, sizeof bytearray_getitem_text - 1, sizeof bytearray_getitem_text - 1, (unsigned char *)bytearray_getitem_text};
static const char bytearray_setitem_text[] = "setitem: index outside bytearray";
static const struct B_str bytearray_setitem_msg = {&B_strG_methods, sizeof bytearray_setitem_text - 1, sizeof bytearray_setitem_text - 1, (unsigned char *)bytearray_setitem_text};
static const char bytearray_delitem_text[] = "delitem: index outside bytearray";
static const struct B_str bytearray_delitem_msg = {&B_strG_methods, sizeof bytearray_delitem_text - 1, sizeof bytearray_delitem_text - 1, (unsigned char *)bytearray_delitem_text};

int64_t B_bytearray_getitem(B_bytearray self, int64_t ix) {
    int64_t ix0 = ix < 0 ? self->nbytes + ix : ix;
    if (ix0<0 || ix0 >= self->nbytes)
        B_IndexError_raise(ix0, (B_str)&bytearray_getitem_msg);
    return (int64_t)self->str[ix0];
}

B_NoneType B_bytearray_setitem(B_bytearray self, int64_t ix, int64_t val) {
    int64_t ix0 = ix < 0 ? self->nbytes + ix : ix;
    if (ix0<0 || ix0 >= self->nbytes)
        B_IndexError_raise(ix0, (B_str)&bytearray_setitem_msg);
    if (val<0 || val>255)
        RAISE_EXC(&B_str_invalid_bytearray_value_error);
    self->str[ix0] = (unsigned char)val;
    return B_None;
}

B_NoneType B_bytearray_delitem(B_bytearray self, int64_t ix) {
    int64_t ix0 = ix < 0 ? self->nbytes + ix : ix;
    int64_t len = self->nbytes;
    if (ix0 < 0 || ix0 >= len)
        B_IndexError_raise(ix0, (B_str)&bytearray_delitem_msg);
    memmove(self->str + ix0,self->str + (ix0 + 1),len-(ix0+1));
    self->nbytes--;
    return B_None;
}

B_int B_SequenceD_bytearrayD___getitem__ (B_SequenceD_bytearray wit, B_bytearray self, B_int n) {
    return toB_int(B_bytearray_getitem(self, n->val));
}

B_NoneType B_SequenceD_bytearrayD___setitem__ (B_SequenceD_bytearray wit, B_bytearray self, B_int n, B_int v) {
    return B_bytearray_setitem(self, n->val, v->val);
}

B_NoneType B_SequenceD_bytearrayD___delitem__ (B_SequenceD_bytearray wit, B_bytearray self, B_int n) {
    return B_bytearray_delitem(self, n->val);
}

B_NoneType B_SequenceD_bytearrayD_insert(B_SequenceD_bytearray wit, B_bytearray self, int64_t n, B_int elem) {
    return B_bytearray_insert(self, n, elem->val);
}

B_NoneType B_bytearray_insert(B_bytearray self, int64_t n, int64_t elem) {
    if (elem < 0 || elem > 255)
        RAISE_EXC(&B_str_invalid_bytearray_insert_error);
    int64_t ix = n;
    int64_t len = self->nbytes;
    expand_bytearray(self,1);
    int64_t ix0 = ix < 0 ? (len+ix < 0 ? 0 : len+ix) : (ix < len ? ix : len);
    memmove(self->str + (ix0 + 1),
            self->str + ix0 ,
            len - ix0);
    self->str[ix0] = (unsigned char)(elem & 0xff);
    self->nbytes++;
    return B_None;
}

B_NoneType B_SequenceD_bytearrayD_append(B_SequenceD_bytearray wit, B_bytearray self, B_int elem) {
    return B_bytearray_append(self, elem->val);
}

B_NoneType B_bytearray_append(B_bytearray self, int64_t elem) {
    if (elem < 0 || elem > 255)
        RAISE_EXC(&B_str_invalid_bytearray_append_error);
    expand_bytearray(self,1);
    self->str[self->nbytes++] = (unsigned char)(elem & 0xff);
    return B_None;
}

B_NoneType B_SequenceD_bytearrayD_reverse(B_SequenceD_bytearray wit, B_bytearray self) {
    return B_bytearray_reverse(self);
}

B_NoneType B_bytearray_reverse(B_bytearray self) {
    int64_t len = self->nbytes;
    for (int64_t i = 0; i < len/2; i++) {
        unsigned char tmp = self->str[i];
        self->str[i] = self->str[len-1-i];
        self->str[len-1-i] = tmp;
    }
    return B_None;
}

B_Iterator B_SequenceD_bytearrayD___reversed__(B_SequenceD_bytearray wit, B_bytearray self) {
    return B_bytearray_reversed(self);
}

B_Iterator B_bytearray_reversed(B_bytearray self) {
    B_bytearray copy = B_bytearrayD_copy(self);
    B_bytearray_reverse(copy);
    return (B_Iterator)$NEW(B_IteratorD_bytearray,copy);
}

B_bytearray B_SequenceD_bytearrayD___getslice__(B_SequenceD_bytearray wit, B_bytearray self, B_slice slc) {
    return B_bytearray_getslice(self, slc);
}

B_NoneType B_SequenceD_bytearrayD___setslice__(B_SequenceD_bytearray wit, B_bytearray self, B_Iterable wit2, B_slice slc, $WORD iter) {
    return B_bytearray_setslice(self, wit2, slc, iter);
}

B_NoneType B_bytearray_setslice(B_bytearray self, B_Iterable wit2, B_slice slc, $WORD iter) {
    B_Iterator it = wit2->$class->__iter__(wit2,iter);
    int64_t len = self->nbytes;
    B_bytearray other;
    NEW_UNFILLED_BYTEARRAY(other,0);
    $WORD next;
    while (it->$class->__next__(it, &next)) {
        B_bytearray_append(other, fromB_int((B_int)(next)));
    }
    int64_t olen = other->nbytes;
    int64_t start, stop, step, slen;
    normalize_slice(slc, len, &slen, &start, &stop, &step);
    if (step != 1 && olen != slen) {
        RAISE_EXC(&B_str_invalid_bytearray_slice_error);
    }
    int64_t copy = olen <= slen ? olen : slen;
    int64_t t = start;
    for (int64_t i= 0; i<copy; i++) {
        self->str[t] = other->str[i];
        t += step;
    }
    if (olen == slen)
        return B_None;
    // now we know that step=1
    if (olen < slen) {
        memmove(self->str + start + copy,
                self->str + start + slen,
                len-(start+slen));
        self->nbytes-=slen-olen;
        return B_None;
    } else {
        expand_bytearray(self,olen-slen);
        int64_t rest = len - (start+copy);
        int64_t incr = olen - slen;
        memmove(self->str + start + copy + incr,
                self->str + start + copy,
                rest);
        for (int64_t i = copy; i < olen; i++)
            self->str[start+i] = other->str[i];
        self->nbytes += incr;
    }
    return B_None;
}

B_NoneType B_SequenceD_bytearrayD___delslice__(B_SequenceD_bytearray wit, B_bytearray self, B_slice slc) {
    return B_bytearray_delslice(self, slc);
}

B_NoneType B_bytearray_delslice(B_bytearray self, B_slice slc) {
    int64_t len = self->nbytes;
    int64_t start, stop, step, slen;
    normalize_slice(slc, len, &slen, &start, &stop, &step);
    if (slen==0) return B_None;
    if (step < 0) {
        // The loop below needs a positive step: delete the same bytes,
        // taking them in increasing order
        start += (slen-1)*step;
        step = -step;
    }
    unsigned char *p = self->str + start;
    for (int64_t i=0; i<slen-1; i++) {
        memmove(p,p+i+1,step-1);
        p+=step-1;
    }
    memmove(p,p+slen,len-1-(start+step*(slen-1)));
    self->nbytes-=slen;
    return B_None;
}

// Sliceable / Indexed sibling wrappers generated by the Sequence hierarchy

B_int B_SliceableD_SequenceD_bytearrayD___getitem__(B_SliceableD_SequenceD_bytearray wit,
                                                     B_bytearray self, B_int n) {
    return B_SequenceD_bytearrayD___getitem__(NULL, self, n);
}

B_bytearray B_SliceableD_SequenceD_bytearrayD___getslice__(B_SliceableD_SequenceD_bytearray wit,
                                                            B_bytearray self, B_slice slc) {
    return B_SequenceD_bytearrayD___getslice__(NULL, self, slc);
}

B_NoneType B_SliceableD_SequenceD_bytearrayD___setslice__(B_SliceableD_SequenceD_bytearray wit,
                                                           B_bytearray self, B_Iterable iterwit,
                                                           B_slice slc, $WORD iter) {
    return B_SequenceD_bytearrayD___setslice__(NULL, self, iterwit, slc, iter);
}

B_NoneType B_SliceableD_SequenceD_bytearrayD___delslice__(B_SliceableD_SequenceD_bytearray wit,
                                                           B_bytearray self, B_slice slc) {
    return B_SequenceD_bytearrayD___delslice__(NULL, self, slc);
}

B_int B_IndexedD_SliceableD_SequenceD_bytearrayD___getitem__(B_IndexedD_SliceableD_SequenceD_bytearray wit,
                                                             B_bytearray self, B_int n) {
    return B_SequenceD_bytearrayD___getitem__(NULL, self, n);
}

B_NoneType B_IndexedD_SliceableD_SequenceD_bytearrayD___setitem__(B_IndexedD_SliceableD_SequenceD_bytearray wit,
                                                                  B_bytearray self, B_int n, B_int val) {
    return B_SequenceD_bytearrayD___setitem__(NULL, self, n, val);
}

B_NoneType B_IndexedD_SliceableD_SequenceD_bytearrayD___delitem__(B_IndexedD_SliceableD_SequenceD_bytearray wit,
                                                                  B_bytearray self, B_int n) {
    return B_SequenceD_bytearrayD___delitem__(NULL, self, n);
}

// Collection


B_Iterator B_CollectionD_SequenceD_bytearrayD___iter__(B_CollectionD_SequenceD_bytearray wit, B_bytearray str) {
    return B_bytearray_iter(str);
}

B_Iterator B_bytearray_iter(B_bytearray str) {
    return (B_Iterator)$NEW(B_IteratorD_bytearray,str);
}

B_bytearray B_CollectionD_SequenceD_bytearrayD___fromiter__(B_CollectionD_SequenceD_bytearray wit, B_Iterable wit2, $WORD iter) {
    return B_bytearray_fromiter(wit2, iter);
}

B_bytearray B_bytearray_fromiter(B_Iterable wit2, $WORD iter) {
    struct bytes_buffer b = bytes_from_iter(wit2, iter, 0);
    B_bytearray result = acton_new(sizeof(struct B_bytearray), &B_bytearrayG_methods,
                                   ACTON_GC_KIND(struct B_bytearray, B_bytearrayG_GCFIELDS));
    result->nbytes = b.length;
    result->str = b.data;
    result->capacity = b.capacity;
    return result;
}

int64_t B_CollectionD_SequenceD_bytearrayD___len__ (B_CollectionD_SequenceD_bytearray wit, B_bytearray str) {
    return  (int64_t)str->nbytes;
}

// Times

B_bytearray B_TimesD_SequenceD_bytearrayD___add__(B_TimesD_SequenceD_bytearray wit, B_bytearray a, B_bytearray b) {
    return B_bytearray_add(a, b);
}

B_bytearray B_bytearray_add(B_bytearray a, B_bytearray b) {
    int64_t nbytes = (int64_t)a->nbytes + b->nbytes;
    check_result_len(nbytes);
    B_bytearray res;
    NEW_UNFILLED_BYTEARRAY(res, nbytes);
    memcpy(res->str, a->str, a->nbytes);
    memcpy(res->str + a->nbytes, b->str, b->nbytes);
    return res;
}

B_bytearray B_TimesD_SequenceD_bytearrayD___zero__(B_TimesD_SequenceD_bytearray wit) {
    return B_bytearray_zero();
}

B_bytearray B_bytearray_zero(void) {
    return toB_bytearray("");
}

B_bytearray B_TimesD_SequenceD_bytearrayD___mul__(B_TimesD_SequenceD_bytearray wit, B_bytearray a, B_int n) {
    return B_bytearray_mul(a, n->val);
}

B_bytearray B_TimesD_SequenceD_bytearrayD___iadd__(B_TimesD_SequenceD_bytearray wit, B_bytearray a, B_bytearray b) {
    return B_bytearray_iadd(a, b);
}

B_bytearray B_bytearray_iadd(B_bytearray a, B_bytearray b) {
    // b can be a, so its length is read before a grows
    int64_t n = b->nbytes;
    if (n == 0)
        return a;
    expand_bytearray(a, n);
    memcpy(a->str + a->nbytes, b->str, n);
    a->nbytes += n;
    return a;
}

// Repeat the bytes of a n times in a, or remove them if n <= 0. Only the added
// copies are written.
B_bytearray B_TimesD_SequenceD_bytearrayD___imul__(B_TimesD_SequenceD_bytearray wit, B_bytearray a, B_int n) {
    return B_bytearray_imul(a, n->val);
}

B_bytearray B_bytearray_imul(B_bytearray a, int64_t n) {
    int64_t nval = n;
    int64_t len = a->nbytes;
    if (nval <= 0) {
        a->nbytes = 0;
        return a;
    }
    if (len == 0 || nval == 1)
        return a;
    // The count times the length could overflow, so the count is checked
    // against how many copies fit instead
    if (nval > MAX_STR_LEN / len)
        RAISE_EXC(&B_str_too_long_error);
    expand_bytearray(a, len * (nval - 1));
    for (int64_t i = 1; i < nval; i++)
        memcpy(a->str + i * len, a->str, len);
    a->nbytes = len * nval;
    return a;
}

// End of bytearray implementation ////////////////////////////////////////////////



// bytes implementation ///////////////////////////////////////////////////////////


// Conversion to and from C strings

B_bytes actBytesFromCString(const char *str) {
    return actBytesFromCStringLength(str, strlen(str));
}

B_bytes actBytesFromCStringCopy(const char *str) {
    return actBytesFromCStringLengthCopy(str, strlen(str));
}

B_bytes actBytesFromCStringLength(const char *str, int64_t len) {
    // As in str_from_c: a borrowed header holds nothing the collector follows
    B_bytes res = acton_new(sizeof(struct B_bytes), &B_bytesG_methods, GC_I_PTRFREE);
    res->nbytes = len;
    res->bytes = (unsigned char *)str;
    res->base = NULL;
    return res;
}

B_bytes actBytesFromCStringLengthCopy(const char *str, int64_t len) {
    B_bytes res;
    NEW_UNFILLED_BYTES(res, len);
    memcpy(res->bytes, str, len);
    return res;
}

// Bytes methods, implementations

// General methods //////////////////////////////////////////////////////////////

// bytes(x) of a bytes x: x itself when it is a block or its bytes lie in
// permanent storage, and a copy into a block of its own of a node or a view
// of a block, which keeps no other value's bytes alive. A new bytes of the
// values of any other iterable.
B_bytes B_bytesG_new(B_Iterable wit, $WORD iter) {
    if (iter != NULL && ((B_bytes)iter)->$class == &B_bytesG_methods) {
        B_bytes b = (B_bytes)iter;
        if (b->bytes == NULL)
            return actBytesFlatten(b);
        if (bytes_block(b) == b || b->base == NULL)
            return b;
        B_bytes res;
        NEW_UNFILLED_BYTES(res, b->nbytes);
        memcpy(res->bytes, b->bytes, b->nbytes);
        return res;
    }
    return bytes_new_from_iter(wit, iter);
}

B_NoneType B_bytesD___init__(B_bytes self, B_Iterable wit, $WORD iter) {
    B_bytes res = bytes_new_from_iter(wit, iter);
    self->nbytes = res->nbytes;
    self->bytes = res->bytes;
    self->base = res;
    return B_None;
}

bool B_bytes_bool(B_bytes s) {
    return s->nbytes > 0;
};

B_str B_bytes_str(B_bytes s) {
    s = actBytesFlat(s);
    struct byte_counts bs = byte_count(s->bytes, s->nbytes);
    bool use_single_quotes = !(bs.dquotes==0 && bs.squotes>0);
    int64_t escaped_quotes = use_single_quotes ? bs.squotes : bs.dquotes;
    int64_t nbytes = (int64_t)s->nbytes + 3 + bs.escaped + 3 * (int64_t)bs.non_printable + escaped_quotes + 3 * (int64_t)bs.non_ascii;
    check_result_len(nbytes);
    B_str res;
    NEW_UNFILLED_STR(res, nbytes, nbytes);
    escape_str(res->bytes+2,s->bytes,res->nbytes-2,s->nbytes,255,use_single_quotes,!use_single_quotes,false,false);
    if (use_single_quotes) {
        res->bytes[1] = '\'';
        res->bytes[res->nbytes-1] = '\'';
    } else {
        res->bytes[1] = '"';
        res->bytes[res->nbytes-1] = '"';
    }
    res->bytes[0] = 'b';
    return res;
}

B_str B_bytes_repr(B_bytes s) {
    return  B_bytes_str(s);
}

void B_bytesD___serialize__(B_bytes str,$Serial$state state) {
    int64_t nWords = (str->nbytes + sizeof($WORD) - 1)/sizeof($WORD); // # $WORDS needed to store str->bytes
    $ROW row = $add_header(BYTES_ID,1+nWords,state);
    int64_t nbytes = str->nbytes;
    memcpy(row->blob,&nbytes,sizeof($WORD));
    actBytesCopyTo((unsigned char *)(row->blob+1), str);
}

B_bytes B_bytesD___deserialize__(B_bytes self, $Serial$state state) {
    $ROW this = state->row;
    state->row =this->next;
    state->row_no++;
    int64_t nbytes;
    memcpy(&nbytes,this->blob,sizeof($WORD));
    B_bytes res;
    NEW_UNFILLED_BYTES(res, nbytes);
    memcpy(res->bytes,this->blob+1,nbytes);
    return res;
}

// A node is copied leaf by leaf, and the copy validated: a leaf of a bytes
// can end inside a char
B_str B_bytesD_decode(B_bytes s) {
    if (s->bytes != NULL)
        return actStrFromCStringLengthCopy((const char *)s->bytes, s->nbytes);
    B_str res;
    NEW_UNFILLED_STR(res, 0, s->nbytes);
    actBytesCopyTo(res->bytes, s);
    return str_filled(res, s->nbytes);
}

// protocol methods ///////////////////////////////////////////////////

// Ord


bool B_OrdD_bytesD___eq__(B_OrdD_bytes wit, B_bytes a, B_bytes b) {
    return B_bytes_eq(a, b);
}

bool B_bytes_eq(B_bytes a, B_bytes b) {
    if (a == b)
        return true;
    if (a->nbytes != b->nbytes)
        return false;
    if (a->bytes != NULL && b->bytes != NULL)
        return memcmp(a->bytes, b->bytes, a->nbytes) == 0;
    return bytes_eq_leaves(a, b);
}

bool B_OrdD_bytesD___ne__(B_OrdD_bytes wit, B_bytes a, B_bytes b) {
    return !B_bytes_eq(a, b);
}

bool B_OrdD_bytesD___lt__(B_OrdD_bytes wit, B_bytes a, B_bytes b) {
    return B_bytes_lt(a, b);
}

bool B_bytes_lt(B_bytes a, B_bytes b) {
    if (a->bytes == NULL || b->bytes == NULL) {
        act_chunks ia, ib;
        actBytesChunks(&ia, a);
        actBytesChunks(&ib, b);
        return chunks_compare(&ia, &ib) < 0;
    }
    int64_t minl = a->nbytes < b->nbytes ? a->nbytes : b->nbytes;
    int c = memcmp(a->bytes, b->bytes, minl);
    return c < 0 || (c == 0 && a->nbytes < b->nbytes);
}

bool B_OrdD_bytesD___le__(B_OrdD_bytes wit, B_bytes a, B_bytes b) {
    return !B_bytes_lt(b, a);
}

bool B_OrdD_bytesD___gt__(B_OrdD_bytes wit, B_bytes a, B_bytes b) {
    return B_bytes_lt(b, a);
}

bool B_OrdD_bytesD___ge__(B_OrdD_bytes wit, B_bytes a, B_bytes b) {
    return !B_bytes_lt(a, b);
}

// Container

// Iterable ///////////////////////////////////////////////////////////////////////////

B_NoneType B_IteratorD_bytesD_init(B_IteratorD_bytes self, B_bytes str) {
    self->src = str;
    self->nxt = 0;
    self->leaf_end = 0;
    self->base = 0;
    return B_None;
}

// An iterator of the class kind, which the collector marks by src
B_IteratorD_bytes B_IteratorD_bytesG_new(B_bytes str) {
    B_IteratorD_bytes it = acton_new(sizeof(struct B_IteratorD_bytes), &B_IteratorD_bytesG_methods, ACTON_GC_CLASS_KIND);
    B_IteratorD_bytesD_init(it, str);
    return it;
}

B_Iterator B_bytes_iter_init(B_IteratorD_bytes iter, B_bytes src) {
    iter->$class = &B_IteratorD_bytesG_methods;
    B_IteratorD_bytesD_init(iter, src);
    return (B_Iterator)iter;
}

void B_IteratorD_bytesD_serialize(B_IteratorD_bytes self,$Serial$state state) {
    $step_serialize(self->src,state);
    $step_serialize(toB_int(self->nxt),state);
}


B_IteratorD_bytes B_IteratorD_bytes$_deserialize(B_IteratorD_bytes res, $Serial$state state) {
    if (!res) {
        res = acton_new(sizeof(struct B_IteratorD_bytes), &B_IteratorD_bytesG_methods, ACTON_GC_CLASS_KIND);
        $DREGISTER(res, state);
    }
    ACTON_STORE(res, res->src, (B_bytes)$step_deserialize(state));
    res->nxt = fromB_int((B_int)$step_deserialize(state));
    res->leaf_end = 0;
    res->base = 0;
    return res;
}

bool B_IteratorD_bytesD_bool(B_IteratorD_bytes self) {
    return true;
}

B_str B_IteratorD_bytesD_str(B_IteratorD_bytes self) {
    return $FORMAT("<bytes iterator object at %p>", self);
}
// As in the iterator over a str
static bool bytes_iter_leaf(B_IteratorD_bytes self, int64_t nxt) {
    B_bytes src = self->src;
    if (nxt >= src->nbytes)
        return false;
    int64_t start = 0;
    B_bytes leaf = src->bytes != NULL ? src : bytes_leaf_at(src, nxt, &start);
    self->leaf_end = start + leaf->nbytes;
    self->base = (uintptr_t)leaf->bytes - (uintptr_t)start;
    return true;
}

static bool B_IteratorD_bytesD_next(B_IteratorD_bytes self, $WORD *out) {
    int64_t nxt = self->nxt;
    if (nxt >= self->leaf_end && !bytes_iter_leaf(self, nxt))
        return false;
    unsigned char c = *(unsigned char *)(self->base + (uintptr_t)nxt);
    self->nxt = nxt + 1;
    *out = (B_value)toB_int(c);
    return true;
}

struct B_IteratorD_bytesG_class B_IteratorD_bytesG_methods = {"B_IteratorD_bytes",0,UNASSIGNED,($SuperG_class)&B_IteratorG_methods, B_IteratorD_bytesD_init,
                                                        B_IteratorD_bytesD_serialize, B_IteratorD_bytes$_deserialize,
                                                        B_IteratorD_bytesD_next
};

B_Iterator B_ContainerD_bytesD___iter__(B_ContainerD_bytes wit, B_bytes str) {
    return B_bytes_iter(str);
}

B_Iterator B_bytes_iter(B_bytes str) {
    return (B_Iterator)B_IteratorD_bytesG_new(str);
}

B_bytes B_ContainerD_bytesD___fromiter__(B_ContainerD_bytes wit, B_Iterable wit2, $WORD iter) {
    return B_bytesG_new(wit2, iter);
}

int64_t B_ContainerD_bytesD___len__ (B_ContainerD_bytes wit, B_bytes str) {
    return (int64_t)str->nbytes;
}

bool B_ContainerD_bytesD___contains__(B_ContainerD_bytes wit, B_bytes str, B_int n) {
    return B_bytes_contains(str, n->val);
}

bool B_bytes_contains(B_bytes str, int64_t n) {
    if (n < 0 || n > 255)
        return false;
    act_chunks it;
    actBytesChunks(&it, str);
    const unsigned char *p;
    int64_t len;
    while (actChunkNext(&it, &p, &len)) {
        if (memchr(p, (int)n, len) != NULL)
            return true;
    }
    return false;
}

bool B_ContainerD_bytesD___containsnot__(B_ContainerD_bytes wit, B_bytes str, B_int n) {
    return !B_bytes_contains(str, n->val);
}

// ISliceable

static const char bytes_getitem_text[] = "getitem: index outside bytes";
static const struct B_str bytes_getitem_msg = {&B_strG_methods, sizeof bytes_getitem_text - 1, sizeof bytes_getitem_text - 1, (unsigned char *)bytes_getitem_text};

int64_t B_bytes_getitem(B_bytes str, int64_t ix) {
    int64_t ix0 = ix < 0 ? str->nbytes + ix : ix;
    if (ix0<0 || ix0 >= str->nbytes)
        B_IndexError_raise(ix0, (B_str)&bytes_getitem_msg);
    if (str->bytes == NULL) {
        int64_t start;
        B_bytes leaf = bytes_leaf_at(str, ix0, &start);
        return (int64_t)leaf->bytes[ix0 - start];
    }
    return (int64_t)str->bytes[ix0];
}

B_int B_ISliceableD_bytesD___getitem__ (B_ISliceableD_bytes wit, B_bytes str, B_int n) {
    return toB_int(B_bytes_getitem(str, n->val));
}

B_bytes B_ISliceableD_bytesD___getslice__(B_ISliceableD_bytes wit, B_bytes str, B_slice slc) {
    return B_bytes_getslice(str, slc);
}

// Times


B_bytes B_TimesD_bytesD___add__(B_TimesD_bytes wit, B_bytes s, B_bytes t) {
    return B_bytes_add(s, t);
}

// s + t by the rules of B_str_add
B_bytes B_bytes_add(B_bytes s, B_bytes t) {
    if (s->nbytes == 0)
        return t;
    if (t->nbytes == 0)
        return s;
    int64_t nbytes = s->nbytes + t->nbytes;
    check_result_len(nbytes);
    if (nbytes <= STR_COPY_LIMIT)
        return bytes_concat_copy(s, t);
    check_memory_limit(nbytes);
    if (t->bytes != NULL && t->nbytes <= STR_COPY_LIMIT) {
        if (s->bytes != NULL) {
            if (s->nbytes <= STR_COPY_LIMIT)
                return bytes_concat_copy(s, t);
        } else {
            B_bytesN n = (B_bytesN)s;
            if (n->right->bytes != NULL && n->right->nbytes <= STR_COPY_LIMIT)
                return bytes_node(n->left, bytes_concat_copy(n->right, t));
        }
    }
    if (s->bytes != NULL && s->nbytes <= STR_COPY_LIMIT && t->bytes == NULL) {
        B_bytesN n = (B_bytesN)t;
        if (n->left->bytes != NULL && s->nbytes + n->left->nbytes <= STR_COPY_LIMIT)
            return bytes_node(bytes_concat_copy(s, n->left), n->right);
    }
    return val_join(s, t, true);
}

B_bytes B_TimesD_bytesD___zero__(B_TimesD_bytes wit) {
    return B_bytes_zero();
}

B_bytes B_bytes_zero(void) {
    return &null_bytes_struct;
}

B_bytes B_TimesD_bytesD___mul__(B_TimesD_bytes wit, B_bytes a, B_int n) {
    return B_bytes_mul(a, n->val);
}

// Hashable


B_NoneType B_HashableD_bytesD_hash(B_HashableD_bytes wit, B_bytes a, B_hasher h) {
    return B_bytes_hash(a, h);
}

B_NoneType B_bytes_hash(B_bytes a, B_hasher h) {
    if (a->bytes != NULL) {
        zig_hash_wyhash_update(h->_hasher, a->bytes, a->nbytes);
        return B_None;
    }
    act_chunks it;
    actBytesChunks(&it, a);
    const unsigned char *p;
    int64_t n;
    while (actChunkNext(&it, &p, &n))
        zig_hash_wyhash_update(h->_hasher, p, n);
    return B_None;
}

// Builtin functions involving strings /////////////////////////////////////////////

B_str B_ascii(B_Show witness, $WORD v) {
    B_str s = actStrFlat(witness->$class->__str__(witness, v));
    struct byte_counts bs = byte_count(s->bytes, s->nbytes);
    //    printf("%d %d %d %d %d %d\n",bs.escaped,bs.squotes,bs.dquotes,bs.printable,bs.non_printable,bs.non_ascii);
    bool use_single_quotes = !(bs.dquotes==0 && bs.squotes>0);
    int64_t escaped_quotes = use_single_quotes ? bs.squotes : bs.dquotes;
    int64_t nbytes = (int64_t)s->nbytes + 2 + bs.escaped + 3 * (int64_t)bs.non_printable + escaped_quotes + 3 * (int64_t)bs.non_ascii;
    check_result_len(nbytes);
    B_str res;
    // Every byte from 127 up is escaped, so the result is ASCII and has as
    // many chars as bytes
    NEW_UNFILLED_STR(res, nbytes, nbytes);
    escape_str(res->bytes + 1, s->bytes, res->nbytes - 1, s->nbytes, 255, use_single_quotes, !use_single_quotes, false, false);
    if (use_single_quotes) {
        res->bytes[0] = '\'';
        res->bytes[res->nbytes-1] = '\'';
    } else {
        res->bytes[0] = '"';
        res->bytes[res->nbytes-1] = '"';
    }
    return res;
}

static uint64_t integral_magnitude(B_Integral wit, $WORD n, int *sign) {
    // u64 values must not pass through the signed __int__ conversion.
    if (wit->$class == (struct B_IntegralG_class *)&B_IntegralD_u64G_methods) {
        *sign = 0;
        return ((B_u64)n)->val;
    }
    int64_t v = wit->$class->__int__(wit,n);
    *sign = v<0;
    // Unsigned negation also handles the minimum signed int.
    return *sign ? -(uint64_t)v : (uint64_t)v;
}

B_str B_bin(B_Integral wit, $WORD n) {
    int sign;
    uint64_t magnitude = integral_magnitude(wit,n,&sign);
    int nbits = 1;
    uint64_t u = magnitude;
    if (u & 0xffffffff00000000) {
        u >>= 32; nbits += 32;
    }
    if (u & 0x00000000ffff0000) {
        u >>= 16; nbits += 16;
    }
    if (u & 0x000000000000ff00) {
        u >>= 8; nbits += 8;
    }
    if (u & 0x00000000000000f0) {
        u >>= 4; nbits += 4;
    }
    if (u & 0x000000000000000c) {
        u >>= 2; nbits += 2;
    }
    if (u & 0x0000000000000002) {
        u >>= 1; nbits += 1;
    }
    B_str res;
    int nbytes = sign+2+nbits;
    NEW_UNFILLED_STR(res,nbytes,nbytes);
    unsigned char *p = res->bytes;
    if (sign) {
        *p = '-'; p++;
    }
    *p = '0'; p++;
    *p = 'b'; p++;
    u = magnitude;
    for (int i = nbits-1; i>=0; i--) {
        *p = (u >> i) & 1 ? '1' : '0'; p++;
    }
    return res;
}

B_str B_chr(B_Integral wit, $WORD n) {
    int64_t v = wit->$class->__int__(wit,n);
    // Surrogates are not characters and have no UTF-8 encoding
    if (v >=  0x110000 || (v >= 0xd800 && v <= 0xdfff))
        RAISE_EXC(&B_str_invalid_code_point_error);
    if (v >= 0 && v < ASCII_CHAR_TABLE_SIZE)
        return &ascii_char_strs[v];
    unsigned char code[4];
    int nbytes = utf8proc_encode_char((int)v,(unsigned char*)&code);
    if (nbytes==0)
        RAISE_EXC(&B_str_invalid_code_point_error);
    B_str res;
    NEW_UNFILLED_STR(res,1,nbytes);
    for (int i=0; i<nbytes; i++)
        res->bytes[i] = code[i];
    return res;
}

B_str B_hex(B_Integral wit, $WORD n) {
    unsigned char *hexdigits = (unsigned char *)"0123456789abcdef";
    int sign;
    uint64_t magnitude = integral_magnitude(wit,n,&sign);
    int nhexs = 1;
    uint64_t u = magnitude;
    if (u & 0xffffffff00000000) {
        u >>= 32; nhexs += 8;
    }
    if (u & 0x00000000ffff0000) {
        u >>= 16; nhexs += 4;
    }
    if (u & 0x000000000000ff00) {
        u >>= 8; nhexs += 2;
    }
    if (u & 0x00000000000000f0) {
        u >>= 4; nhexs += 1;
    }
    B_str res;
    int nbytes = sign+2+nhexs;
    NEW_UNFILLED_STR(res,nbytes,nbytes);
    unsigned char *p = res->bytes;
    if (sign) {
        *p = '-'; p++;
    }
    *p = '0'; p++;
    *p = 'x'; p++;
    u = magnitude;
    for (int i = nhexs-1; i>=0; i--) {
        *p = hexdigits[(u>>(4*i)) & 0xf]; p++;
    }
    return res;
}

int64_t B_ord(B_str c) {
    if(c->nchars != 1)
        RAISE_EXC(&B_str_invalid_ord_error);
    int cp;
    int cpnbytes = utf8proc_iterate(c->bytes,-1,&cp);
    if (cpnbytes < 0)
        RAISE_EXC(&B_str_invalid_ord_error);
    return (int64_t)cp;
}

// Auxiliary function used in __str__ for collections ////////////////////////////

B_str B_strD_join_par(char lpar, B_list elems, char rpar) {
    char *s = ", ";
    int64_t len = elems->length;
    int64_t totchars = 2;  //parens
    int64_t totbytes = 2;
    B_str nxt;
    // The total is checked as it grows, so it can't overflow before it is
    // checked
    for (int64_t i = 0; i < len; i++) {
        nxt = (B_str)elems->data[i];
        totchars += nxt->nchars;
        totbytes += nxt->nbytes;
        check_result_len(totbytes);
    }
    if (len > 1) {
        totchars += (len - 1) * 2; // 2 is length of ", "
        totbytes += (len - 1) * 2;
        check_result_len(totbytes);
    }
    B_str res;
    NEW_UNFILLED_STR(res, totchars, totbytes);
    res->bytes[0] = lpar;
    res->bytes[totbytes-1] = rpar;
    if (len > 0) {
        unsigned char *p = res->bytes+1;
        nxt = elems->data[0];
        actStrCopyTo(p, nxt);
        p += nxt->nbytes;
        for (int64_t i=1; i<len; i++) {
            nxt = (B_str)elems->data[i];
            memcpy(p,s,2);
            p += 2;
            actStrCopyTo(p, nxt);
            p += nxt->nbytes;
        }
    }
    return res;
}

B_str $default__str__(B_value self) {
    return $FORMAT("<%s object at %p>", self->$class->$name, self);
}


B_str $FORMAT(const char *format, ...) {
    va_list args;
    va_start(args, format);

    va_list args_copy;
    va_copy(args_copy, args);
    int size = vsnprintf(NULL, 0, format, args_copy);
    va_end(args_copy);

    if (size < 0) {
        va_end(args);
        RAISE_EXC(&B_str_invalid_format_error);
    }

    // vsnprintf writes a NUL after the text, for which the value gets one
    // byte more than it keeps
    B_str res;
    NEW_UNFILLED_STR(res, 0, (int64_t)size + 1);
    vsnprintf((char *)res->bytes, size + 1, format, args);
    va_end(args);
    return str_filled(res, size);
}

// The result of $FORMAT_len as it is written: res, whose data of cap bytes
// holds len bytes so far. A longer result is copied into a new value.
struct format_buf {
    B_str res;
    int64_t len;
    int64_t cap;
};

// Make room for n more bytes and the terminator of the result. The result is
// checked as it grows, by lengths and widths of at most MAX_STR_LEN, so the
// sum can't overflow before it is checked.
static void format_reserve(struct format_buf *b, int64_t n) {
    check_result_len(b->len + n);
    if (b->len + n < b->cap)
        return;
    int64_t cap = b->cap * 2;
    if (cap < b->len + n + 1)
        cap = b->len + n + 1;
    B_str res;
    NEW_UNFILLED_STR(res, 0, cap);
    memcpy(res->bytes, b->res->bytes, b->len);
    b->res = res;
    b->cap = cap;
}

static void format_append(struct format_buf *b, const char *s, int64_t n) {
    format_reserve(b, n);
    memcpy(b->res->bytes + b->len, s, n);
    b->len += n;
}

static void format_pad(struct format_buf *b, int64_t n) {
    if (n <= 0)
        return;
    format_reserve(b, n);
    memset(b->res->bytes + b->len, ' ', n);
    b->len += n;
}

// Copies the first n bytes of s, a node, to dst. Out of line, as is
// actStrCopyTo, since the caller may allocate dst.
static __attribute__((noinline)) void str_copy_start(unsigned char *dst, B_str s, int64_t n) {
    act_chunks it;
    actStrChunks(&it, s);
    const unsigned char *p;
    int64_t len;
    int64_t done = 0;
    while (done < n && actChunkNext(&it, &p, &len)) {
        int64_t k = len < n - done ? len : n - done;
        memcpy(dst + done, p, k);
        done += k;
    }
}

// Append the first n bytes of s
static void format_append_str(struct format_buf *b, B_str s, int64_t n) {
    if (s->bytes != NULL) {
        format_append(b, (const char *)s->bytes, n);
        return;
    }
    format_reserve(b, n);
    str_copy_start(b->res->bytes + b->len, s, n);
    b->len += n;
}

// Append s, cut to prec characters and padded with spaces to width characters
// (a negative width or prec means none was given).
static void format_str(struct format_buf *b, B_str s, bool left, int width, int prec) {
    int64_t nchars = s->nchars;
    int64_t nbytes = s->nbytes;
    if (prec >= 0 && prec < nchars) {
        nbytes = str_char_offset(s, prec);
        nchars = prec;
    }
    if (!left)
        format_pad(b, width - nchars);
    format_append_str(b, s, nbytes);
    if (left)
        format_pad(b, width - nchars);
}

// Append one numeric conversion, which spec (like "%-8.3f") describes completely.
static void format_printf(struct format_buf *b, const char *spec, ...) {
    va_list args, args_copy;
    va_start(args, spec);
    va_copy(args_copy, args);
    int n = vsnprintf(NULL, 0, spec, args_copy);
    va_end(args_copy);
    if (n < 0) {
        va_end(args);
        RAISE_EXC(&B_str_invalid_format_error);
    }
    format_reserve(b, n);
    vsnprintf((char *)b->res->bytes + b->len, n + 1, spec, args);
    va_end(args);
    b->len += n;
}

// Read the decimal number at *p, if any, and step past it; -1 if there is none.
static int format_count(const char **p, const char *end) {
    int64_t n = -1;
    while (*p < end && **p >= '0' && **p <= '9') {
        n = (n < 0 ? 0 : n) * 10 + (**p - '0');
        if (n > INT_MAX)
            RAISE_EXC(&B_str_invalid_format_error);
        (*p)++;
    }
    return n;
}

static bool format_is(const char *set, char c) {
    return c != '\0' && strchr(set, c) != NULL;
}

// One conversion of a format, from its % to its letter
struct format_conv {
    // The spec handed to snprintf, with any * width or precision filled in,
    // and its length so far
    char spec[64];
    int k;
    bool left;
    // A width or precision of -1 means that none was given
    int width;
    int prec;
    const char *lenmod;
    int nlenmod;
    char conv;
};

// Read the conversion that starts after the % at p into c, with any * width
// and precision from args, and return the offset in the format after it.
static const char *format_parse(const char *p, const char *end, va_list *args, struct format_conv *c) {
    c->k = 0;
    c->spec[c->k++] = '%';
    c->left = false;
    while (p < end && format_is("#0- +", *p)) {
        c->left |= *p == '-';
        if (c->k < 16)
            c->spec[c->k++] = *p;
        p++;
    }
    if (p < end && *p == '*') {
        c->width = va_arg(*args, int);
        p++;
        if (c->width < 0) {
            if (c->width == INT_MIN)
                RAISE_EXC(&B_str_invalid_format_error);
            c->width = -c->width;
            c->left = true;
            c->spec[c->k++] = '-';
        }
    } else
        c->width = format_count(&p, end);
    c->prec = -1;
    if (p < end && *p == '.') {
        p++;
        if (p < end && *p == '*') {
            c->prec = va_arg(*args, int);
            p++;
        } else {
            c->prec = format_count(&p, end);
            if (c->prec < 0)
                c->prec = 0;
        }
    }
    c->lenmod = p;
    while (p < end && format_is("hlL", *p))
        p++;
    c->nlenmod = p - c->lenmod < 3 ? p - c->lenmod : 3;
    if (p == end)
        RAISE_EXC(&B_str_invalid_format_error);
    c->conv = *p++;
    return p;
}

// The length of the result of $FORMAT_len for format and the arguments in
// args, or more: exact for the literal text and the width of each conversion,
// at least the length of a %s argument and an estimate for the others, which
// the buffer grows past if it is short. An error in the format stops the
// count; the formatting finds and raises it.
static int64_t format_size(const char *format, int64_t nbytes, va_list *args) {
    int64_t n = 0;
    const char *p = format;
    const char *end = format + nbytes;
    while (p < end) {
        const char *pct = memchr(p, '%', end - p);
        if (pct == NULL) {
            n += end - p;
            break;
        }
        n += pct - p;
        struct format_conv c;
        p = format_parse(pct + 1, end, args, &c);
        int64_t width = c.width > 0 ? c.width : 0;
        int64_t prec = c.prec > 0 ? c.prec : 0;
        if (c.conv == '%') {
            n += 1;
        } else if (format_is("sra", c.conv)) {
            B_str s = va_arg(*args, B_str);
            // repr() and ascii() add quotes, and escapes that the buffer
            // grows for
            n += s->nbytes + width + (c.conv == 's' ? 0 : 2);
        } else if (format_is("diouxXc", c.conv)) {
            (void)va_arg(*args, int64_t);
            n += 24 + width + prec;
        } else if (format_is("eEfFgG", c.conv)) {
            (void)va_arg(*args, double);
            n += 32 + width + prec;
        } else
            break;
        // Each term is at most MAX_STR_LEN plus two widths, so the sum can't
        // overflow before the first term past MAX_STR_LEN stops it
        if (n > MAX_STR_LEN)
            break;
    }
    return n;
}

// The formatting behind Acton's % operator and interpolated strings. Unlike
// $FORMAT, the format is nbytes long rather than NUL-terminated, and a %s, %r
// or %a argument is a B_str rather than a char *, so NUL bytes are kept in both.
// Width and precision of those conversions count characters; %r and %a insert
// repr() and ascii() of the string. Each other conversion is handed to
// snprintf on its own, with the length modifier the compiler has added (%ld).
B_str $FORMAT_len(const char *format, int64_t nbytes, ...) {
    va_list args, sizing;
    va_start(args, nbytes);
    va_copy(sizing, args);
    int64_t size = format_size(format, nbytes, &sizing);
    va_end(sizing);
    // A result too long for a str raises as the buffer grows to it
    int64_t cap = size <= MAX_STR_LEN ? size + 1 : nbytes + 16;
    struct format_buf b = {NULL, 0, cap};
    NEW_UNFILLED_STR(b.res, 0, cap);
    const char *p = format;
    const char *end = format + nbytes;
    while (p < end) {
        const char *pct = memchr(p, '%', end - p);
        if (pct == NULL) {
            format_append(&b, p, end - p);
            break;
        }
        format_append(&b, p, pct - p);
        struct format_conv c;
        p = format_parse(pct + 1, end, &args, &c);

        if (c.conv == '%') {
            format_append(&b, "%", 1);
        } else if (format_is("sra", c.conv)) {
            B_str s = va_arg(args, B_str);
            if (c.conv == 'r')
                s = B_str_repr(s);
            else if (c.conv == 'a')
                s = B_ascii((B_Show)B_ShowD_strG_witness, s);
            format_str(&b, s, c.left, c.width, c.prec);
        } else {
            if (c.width >= 0)
                c.k += snprintf(c.spec + c.k, sizeof c.spec - c.k, "%d", c.width);
            if (c.prec >= 0)
                c.k += snprintf(c.spec + c.k, sizeof c.spec - c.k, ".%d", c.prec);
            // The compiler passes every integer as an int64_t, which is a
            // long long on some platforms, so it is printed with ll
            bool integer = format_is("diouxX", c.conv);
            memcpy(c.spec + c.k, integer ? "ll" : c.lenmod, integer ? 2 : c.nlenmod);
            c.k += integer ? 2 : c.nlenmod;
            c.spec[c.k++] = c.conv;
            c.spec[c.k] = '\0';
            if (integer)
                format_printf(&b, c.spec, (long long)va_arg(args, int64_t));
            else if (c.conv == 'c')
                format_printf(&b, c.spec, (wint_t)va_arg(args, int64_t));
            else if (format_is("eEfFgG", c.conv))
                format_printf(&b, c.spec, va_arg(args, double));
            else {
                va_end(args);
                RAISE_EXC(&B_str_invalid_format_error);
            }
        }
    }
    va_end(args);
    return str_filled(b.res, b.len);
}

// Show/Bool protocol entry points.
B_DEFINE_SHOW(str)
B_DEFINE_BOOL(str)
B_DEFINE_SHOW(bytes)
B_DEFINE_BOOL(bytes)
B_DEFINE_SHOW(bytearray)
B_DEFINE_BOOL(bytearray)
