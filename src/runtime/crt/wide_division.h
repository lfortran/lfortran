#include <fenv.h>

// The widest Linux complex ABIs have no wider type to promote to.
static wide_real infinity_component(wide_real x)
{
    wide_real value = __builtin_isinf(x) ? 1 : 0;
    return __builtin_signbit(x) ? -value : value;
}

// Carry a separate exponent for each component. Scaling both components
// together can lose a subnormal component when the other is near overflow.
typedef struct {
    wide_real fraction;
    int exponent;
} scaled_real;

static scaled_real split_real(wide_real x)
{
    int e;
    wide_real f = wide_frexp(x, &e);
    return (scaled_real){f, e};
}

// Dekker's split recovers the low part of a product without requiring a
// binary128 fma from libm. The operands here are scaled fractions.
static wide_real product_error(wide_real a, wide_real b, wide_real product)
{
    wide_real x = splitter * a, y = splitter * b;
    wide_real ah = x - (x - a), bh = y - (y - b);
    wide_real al = a - ah, bl = b - bh;
    return (((ah*bh - product) + ah*bl) + al*bh) + al*bl;
}

typedef struct {
    wide_real hi, lo;
    int exponent;
} scaled_pair;

// Keep the low parts of both a*c + b*d and c*c + d*d. Rounding either
// before division can move the quotient across a rounding boundary.
static scaled_pair dot(scaled_real a, scaled_real b, scaled_real c, scaled_real d)
{
    wide_real x = a.fraction*c.fraction, y = b.fraction*d.fraction;
    int ex = a.exponent + c.exponent, ey = b.exponent + d.exponent;
    if (x == 0) ex = ey;
    if (y == 0) ey = ex;
    int e = ex > ey ? ex : ey;
    wide_real dx = wide_scale(product_error(a.fraction, c.fraction, x), ex - e);
    wide_real dy = wide_scale(product_error(b.fraction, d.fraction, y), ey - e);
    x = wide_scale(x, ex - e);
    y = wide_scale(y, ey - e);
    wide_real sum = x + y;
    wide_real v = sum - x;
    wide_real error = ((x - (sum - v)) + (y - v)) + (dx + dy);
    wide_real hi = sum + error;
    return (scaled_pair){hi, (sum - hi) + error, e};
}

static wide_real quotient(scaled_pair num, scaled_pair den)
{
    int e = num.exponent - den.exponent;
    wide_real q = num.hi / den.hi;
    wide_real product = q*den.hi;
    wide_real remainder = ((num.hi - product) - product_error(q, den.hi, product))
        + (num.lo - q*den.lo);
    wide_real correction = remainder / den.hi;
    wide_real rounded = q + correction;
    wide_real result = wide_scale(rounded, e);

    // Scaling can round a second time in the subnormal range. At an exact
    // midpoint the unrounded remainder decides which neighbor to keep.
    // |num.hi| <= 2 and den.hi >= 1/4, so |q| <= 8.
    if (e < 0 && e >= min_exponent - 4 && rounded != 0
            && result >= -0x1p-16382L && result <= 0x1p-16382L) {
        wide_real tail = (q - rounded) + correction;
        wide_real diff = rounded - wide_scale(result, -e);
        wide_real half = wide_scale(1, min_exponent - 1 - e);
        if (fegetround() == FE_TONEAREST) {
            if (diff > half || (diff == half && tail > 0)) result += wide_scale(1, min_exponent);
            if (diff < -half || (diff == -half && tail < 0)) result -= wide_scale(1, min_exponent);
        }
    }
    return result;
}

static wide_complex wide_divide(wide_real a, wide_real b, wide_real c, wide_real d)
{
    wide_complex z;
    if (c == 0 && d == 0) {
        wide_real inf = __builtin_signbit(c) ? -__builtin_infl() : __builtin_infl();
        __real__ z = a * inf;
        __imag__ z = b * inf;
        return z;
    }
    wide_real factor = 1;
    if ((__builtin_isinf(c) || __builtin_isinf(d))
            && __builtin_isfinite(a) && __builtin_isfinite(b)) {
        c = infinity_component(c);
        d = infinity_component(d);
        factor = 0;
    } else if ((__builtin_isinf(a) || __builtin_isinf(b))
            && __builtin_isfinite(c) && __builtin_isfinite(d)) {
        a = infinity_component(a);
        b = infinity_component(b);
        factor = __builtin_infl();
    } else if (!__builtin_isfinite(a) || !__builtin_isfinite(b)
            || !__builtin_isfinite(c) || !__builtin_isfinite(d)) {
        __real__ z = __imag__ z = __builtin_nanl("");
        return z;
    } else if (d == 0) {
        // A scalar divisor needs only one rounding. Forming a*c and c*c
        // separately can round a finite quotient up to infinity.
        __real__ z = a / c;
        __imag__ z = b / c;
        return z;
    } else if (c == 0) {
        __real__ z = b / d;
        __imag__ z = -a / d;
        return z;
    }
    scaled_real p = split_real(a), q = split_real(b);
    scaled_real r = split_real(c), s = split_real(d);
    scaled_pair re = dot(p, q, r, s);
    p.fraction = -p.fraction;
    scaled_pair im = dot(q, p, r, s);
    if (factor == 1) {
        scaled_pair den = dot(r, s, r, s);
        __real__ z = quotient(re, den);
        __imag__ z = quotient(im, den);
    } else {
        __real__ z = re.hi * factor;
        __imag__ z = im.hi * factor;
    }
    return z;
}
