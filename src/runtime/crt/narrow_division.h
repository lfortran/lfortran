#include <fenv.h>

// Compare (a*c + b*d)/(c*c + d*d) with hi - lo, where lo is zero
// or a signed power of two. At a rounding boundary even the low part of
// a product can decide whether the final conversion overflows or underflows.
static int compare_quotient(long double a, long double b, long double c,
        long double d, long double hi, long double lo)
{
    long double hc = hi*c, hd = hi*d;
    const long double x[] = {a, b, -hc, -hd, lo*c, lo*d,
        -__builtin_fmal(hi, c, -hc), -__builtin_fmal(hi, d, -hd)};
    const long double y[] = {c, d, c, d, c, d, c, d};
    long double parts[16];
    int n = 0;
    for (int i = 0; i < 8; ++i) {
        long double product = x[i] * y[i];
        long double residual = __builtin_fmal(x[i], y[i], -product);
        // Keep the sum as non-overlapping partials, smallest first.
        for (int j = 0; j < 2; ++j) {
            long double sum = j ? product : residual;
            int k = 0;
            for (int t = 0; t < n; ++t) {
                long double p = parts[t];
                if (__builtin_fabsl(sum) < __builtin_fabsl(p)) {
                    long double tmp = sum;
                    sum = p;
                    p = tmp;
                }
                long double next = sum + p;
                long double error = p - (next - sum);
                if (error != 0) parts[k++] = error;
                sum = next;
            }
            if (sum != 0) parts[k++] = sum;
            n = k;
        }
    }
    return n == 0 ? 0 : (parts[n-1] < 0 ? -1 : 1);
}

static long double narrow_component(long double value, long double a, long double b,
        long double c, long double d, long double limit, long double half_ulp,
        long double half_min)
{
    long double magnitude = __builtin_fabsl(value);
    long double hi, lo, distance;
    if (magnitude > limit - 2*half_ulp && magnitude < limit) {
        hi = limit;
        lo = distance = half_ulp;
    } else if (magnitude > half_min/2 && magnitude < 2*half_min) {
        hi = distance = half_min;
        lo = 0;
    } else {
        if (!(magnitude >= 2*half_min && magnitude < limit)) return value;
        // A widened quotient lies on a midpoint if reflecting its nearest
        // neighbor across it produces another representable neighbor.
        hi = (narrow_real)magnitude;
        if (hi == magnitude) return value;
        lo = hi - magnitude;
        long double other = magnitude - lo;
        if ((narrow_real)other != other) return value;
        distance = __builtin_fabsl(lo);
    }
    // Directed rounding does not have a midpoint. Leave the conversion
    // to the active hardware rounding mode.
    if (fegetround() != FE_TONEAREST) return value;
    int cmp = compare_quotient(value < 0 ? -a : a, value < 0 ? -b : b, c, d, hi, lo);
    // Stay on the correct side of the midpoint but leave the last rounding
    // to the conversion so it raises the IEEE inexact and range exceptions.
    magnitude = (hi - lo) + cmp * (distance / 2);
    return __builtin_copysignl(magnitude, value);
}
