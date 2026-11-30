#include <stdio.h>
#include <string.h>
#include "csnappy_internal.h"
#ifdef SEREAL_CSNAPPY_TEST_STRICT_ALIGNMENT
# undef ARCH_ARM_HAVE_UNALIGNED
# ifndef __arm__
#  define __arm__ 1
# endif
#endif
#include "csnappy_decompress.c"

#define CHECK(condition) do { \
    if (!(condition)) { \
        fprintf(stderr, "check failed at line %d: %s\n", __LINE__, #condition); \
        return 1; \
    } \
} while (0)

int main(void)
{
#if !(defined(__arm__) && !defined(ARCH_ARM_HAVE_UNALIGNED))
    /* The comparison fixed by PR #100 is in the optimized reader. These
     * inputs declare large literals with no payload. The input error must
     * be caught before the destination-capacity check, without allocating
     * a multi-gigabyte buffer. */
    static const unsigned char large_literals[][5] = {
        { 0xfc, 0xff, 0xff, 0xff, 0x7f },
        { 0xfc, 0x00, 0x00, 0x00, 0x80 },
        { 0xfc, 0xfe, 0xff, 0xff, 0xff }
    };
#endif
    static const struct {
        unsigned char bytes[8];
        uint32_t size;
    } copies[] = {
        { { 0, 'a', 1, 1 }, 4 },
        { { 0, 'a', 14, 1, 0 }, 5 },
        { { 0, 'a', 15, 1, 0, 0, 0 }, 7 }
    };
    static const unsigned literal_sizes[] = { 1, 16, 60, 61, 256, 257 };
    char output[512];
    unsigned char input[512];
    uint32_t size, length;
    unsigned i, j, header;
    int result;

#if !(defined(__arm__) && !defined(ARCH_ARM_HAVE_UNALIGNED))
    for (i = 0; i < sizeof(large_literals) / sizeof(large_literals[0]); i++) {
        size = sizeof(output);
        CHECK(csnappy_decompress_noheader((const char *)large_literals[i],
              sizeof(large_literals[i]), output, &size) == CSNAPPY_E_DATA_MALFORMED);
    }
    for (i = 1; i < 5; i++) {
        size = sizeof(output);
        CHECK(csnappy_decompress_noheader("\xfc\x00\x00\x00", i,
              output, &size) == CSNAPPY_E_DATA_MALFORMED);
    }
#endif
    for (i = 0; i < sizeof(literal_sizes) / sizeof(literal_sizes[0]); i++) {
        length = literal_sizes[i];
        if (length <= 60) {
            input[0] = (unsigned char)((length - 1) << 2);
            header = 1;
        } else if (length <= 256) {
            input[0] = 0xf0;
            input[1] = (unsigned char)(length - 1);
            header = 2;
        } else {
            input[0] = 0xf4;
            input[1] = (unsigned char)(length - 1);
            input[2] = (unsigned char)((length - 1) >> 8);
            header = 3;
        }
        for (j = 0; j < length; j++) input[header + j] = (unsigned char)j;
        size = length;
        CHECK(csnappy_decompress_noheader((const char *)input, header + length, output, &size) == CSNAPPY_E_OK);
        CHECK(size == length && memcmp(output, input + header, length) == 0);
        size = length - 1;
        CHECK(csnappy_decompress_noheader((const char *)input, header + length, output, &size) == CSNAPPY_E_OUTPUT_OVERRUN);
        size = sizeof(output);
        CHECK(csnappy_decompress_noheader((const char *)input, header + length - 1, output, &size) == CSNAPPY_E_DATA_MALFORMED);
    }
    for (i = 0; i < sizeof(copies) / sizeof(copies[0]); i++) {
        size = sizeof(output);
        CHECK(csnappy_decompress_noheader((const char *)copies[i].bytes, copies[i].size, output, &size) == CSNAPPY_E_OK);
        CHECK(size == 5 && memcmp(output, "aaaaa", 5) == 0);
    }
    size = 0;
    CHECK(csnappy_decompress_noheader("", 0, output, &size) == CSNAPPY_E_OK && size == 0);
    input[0] = 3; input[1] = 8; memcpy(input + 2, "abc", 3);
    result = csnappy_decompress((const char *)input, 5, output, 3);
    CHECK(result == CSNAPPY_E_OK && memcmp(output, "abc", 3) == 0);
    return 0;
}
