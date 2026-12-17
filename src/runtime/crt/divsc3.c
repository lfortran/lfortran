typedef float narrow_real;
#include "narrow_division.h"

// Compiler-rt scales the denominator but can still overflow the numerator
// before division. Widen the operation, including its intermediate products.
float _Complex __divsc3(float a, float b, float c, float d)
{
    double _Complex x, y;
    __real__ x = a;
    __imag__ x = b;
    __real__ y = c;
    __imag__ y = d;
    double _Complex q = x / y;
    float _Complex z;
    __real__ z = narrow_component(__real__ q, a, b, c, d, 0x1p128L, 0x1p103L, 0x1p-150L);
    __imag__ z = narrow_component(__imag__ q, b, -a, c, d, 0x1p128L, 0x1p103L, 0x1p-150L);
    return z;
}
