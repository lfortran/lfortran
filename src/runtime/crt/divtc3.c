#if __LDBL_MANT_DIG__ == 113 || (defined(__x86_64__) && defined(__SIZEOF_FLOAT128__))
#if __LDBL_MANT_DIG__ == 113
typedef long double wide_real;
typedef long double _Complex wide_complex;
static wide_real wide_frexp(wide_real x, int *e) { return __builtin_frexpl(x, e); }
static wide_real wide_scale(wide_real x, int e) { return __builtin_scalbnl(x, e); }
#else
typedef __float128 wide_real;
typedef _Complex float wide_complex __attribute__((mode(TC)));

// x86-64 libm need not provide the binary128 functions. Form exact powers
// of two and leave the binary128 arithmetic to compiler-rt.
static wide_real wide_scale(wide_real x, int e)
{
    while (e > 16383) {
        x *= 0x1p16383L;
        e -= 16383;
    }
    // Leave room for a fraction below one. Only the final multiply
    // should round a representable result into the subnormal range.
    while (e < -16382) {
        x *= 0x1p-8192L;
        e += 8192;
    }
    return x * __builtin_scalbnl(1.0L, e);
}

static wide_real wide_frexp(wide_real x, int *e)
{
    *e = 0;
    if (x == 0) return x;
    unsigned __int128 bits;
    __builtin_memcpy(&bits, &x, sizeof(bits));
    int exp = (bits >> 112) & 0x7fff;
    if (exp == 0) {
        x *= 0x1p113L;
        __builtin_memcpy(&bits, &x, sizeof(bits));
        exp = (bits >> 112) & 0x7fff;
        *e = -113;
    }
    *e += exp - 16382;
    bits = (bits & ~((unsigned __int128)0x7fff << 112)) | ((unsigned __int128)16382 << 112);
    __builtin_memcpy(&x, &bits, sizeof(x));
    return x;
}
#endif
static const wide_real splitter = 0x1p57L + 1;
static const int min_exponent = -16494;
#include "wide_division.h"

wide_complex __divtc3(wide_real a, wide_real b, wide_real c, wide_real d)
{
    return wide_divide(a, b, c, d);
}
#endif
