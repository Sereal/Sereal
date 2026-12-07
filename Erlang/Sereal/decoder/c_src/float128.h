#ifndef SRL_ERL_FLOAT128_H
#define SRL_ERL_FLOAT128_H
#include <stdint.h>
#include <string.h>

/* Convert an IEEE 754 binary128 value to binary64 using integer operations,
 * so the result does not depend on compiler __float128 support or on the
 * current floating-point rounding mode. hi and lo are the upper and lower
 * 64 bits of the value. Rounding is to nearest, ties to even; overflow gives
 * signed infinity and underflow gives a subnormal or signed zero. NaN payload
 * bits are not kept. */
static inline double srl_binary128_to_double(uint64_t hi, uint64_t lo) {
    uint64_t sign = hi & 0x8000000000000000ULL;
    int exp = (int) ((hi >> 48) & 0x7fff);
    uint64_t frac_hi = hi & 0x0000ffffffffffffULL;  /* top 48 of 112 fraction bits */
    uint64_t bits;
    double d;

    if (exp == 0x7fff) {
        bits = sign | 0x7ff0000000000000ULL;
        if (frac_hi | lo)
            bits |= 0x0008000000000000ULL;          /* quiet NaN */
    } else if (exp == 0) {
        /* zero, or a binary128 subnormal: far below half the smallest
         * binary64 subnormal, so it always rounds to zero */
        bits = sign;
    } else {
        int e = exp - 16383;                        /* unbiased exponent */
        /* the significand with its leading one at bit 63; the 49 fraction
         * bits that do not fit only matter as a sticky bit */
        uint64_t sig = 0x8000000000000000ULL | (frac_hi << 15) | (lo >> 49);
        int sticky = (lo & 0x0001ffffffffffffULL) != 0;
        int shift = 11;                             /* keep 53 bits */
        uint64_t kept, rem, half;

        if (e < -1022)
            shift += -1022 - e;                     /* subnormal result */
        if (shift > 64) {
            bits = sign;                            /* below half the smallest subnormal */
        } else {
            if (shift == 64) {
                kept = 0;
                rem = sig;
            } else {
                kept = sig >> shift;
                rem = sig & ((1ULL << shift) - 1);
            }
            half = 1ULL << (shift - 1);
            if (rem > half || (rem == half && (sticky || (kept & 1))))
                kept++;
            if (e >= -1022) {
                if (kept == (1ULL << 53)) {         /* rounding carried into a new bit */
                    kept >>= 1;
                    e++;
                }
                if (e > 1023)
                    bits = sign | 0x7ff0000000000000ULL;
                else
                    bits = sign | ((uint64_t) (e + 1023) << 52) | (kept & 0x000fffffffffffffULL);
            } else {
                /* a subnormal that rounds up to 2**52 becomes the smallest
                 * normal, which this encoding produces unchanged */
                bits = sign | kept;
            }
        }
    }
    memcpy(&d, &bits, sizeof(d));
    return d;
}
#endif
