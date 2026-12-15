// Use wider division only where long double has the exponent
// range for products of doubles. Otherwise leave __divdc3 to compiler-rt.
#if __LDBL_MAX_EXP__ >= 2 * __DBL_MAX_EXP__
typedef double narrow_real;
#include "narrow_division.h"

double _Complex __divdc3(double a, double b, double c, double d)
{
    // Scalar divisions need no intermediate products. Widening and then
    // narrowing can round a second time, even for an ordinary value like 1/2731.
    double _Complex z;
    if (d == 0 && c != 0 && __builtin_isfinite(c)) {
        __real__ z = a / c;
        __imag__ z = b / c;
        return z;
    }
    if (c == 0 && d != 0 && __builtin_isfinite(d)) {
        __real__ z = b / d;
        __imag__ z = -a / d;
        return z;
    }
    long double _Complex x, y;
    __real__ x = a;
    __imag__ x = b;
    __real__ y = c;
    __imag__ y = d;
    long double _Complex q = x / y;
    __real__ z = narrow_component(__real__ q, a, b, c, d, 0x1p1024L, 0x1p970L, 0x1p-1075L);
    __imag__ z = narrow_component(__imag__ q, b, -a, c, d, 0x1p1024L, 0x1p970L, 0x1p-1075L);
    return z;
}
#endif
