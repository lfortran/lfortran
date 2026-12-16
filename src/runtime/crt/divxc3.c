#if defined(__x86_64__) && __LDBL_MANT_DIG__ == 64
typedef long double wide_real;
typedef long double _Complex wide_complex;
static const wide_real splitter = 0x1p32L + 1;
static const int min_exponent = -16445;
static wide_real wide_frexp(wide_real x, int *e) { return __builtin_frexpl(x, e); }
static wide_real wide_scale(wide_real x, int e) { return __builtin_scalbnl(x, e); }
#include "wide_division.h"

wide_complex __divxc3(wide_real a, wide_real b, wide_real c, wide_real d)
{
    return wide_divide(a, b, c, d);
}
#endif
