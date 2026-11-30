! Specific names whose arguments are default real or default complex
! (ALOG, ALOG10, AMAX1, AMIN1, AMOD, CABS, CSQRT, IFIX, and the other
! default-complex names) follow the default kind. Compile with
! -fdefault-real-8. Double precision is not part of this program:
! gfortran promotes it under this flag alone, and LFortran does not.
program default_real_8_12
    implicit none
    real :: x, a, b
    real :: xs(3)
    complex :: c
    complex :: z
    integer :: i
    integer :: is(3)

    x = 2.0
    a = 3.5
    b = 1.25
    xs = [1.0, 4.0, 9.0]
    c = (3.0, 4.0)

    if (kind(x) /= 8) error stop "kind(real)"
    if (kind(c) /= 8) error stop "kind(complex)"

    if (kind(alog(x)) /= 8) error stop "kind(alog)"
    if (abs(alog(x) - log(x)) > 0) error stop "alog"
    if (abs(alog(xs(3)) - log(xs(3))) > 0) error stop "alog array"

    if (kind(alog10(x)) /= 8) error stop "kind(alog10)"
    if (abs(alog10(x) - log10(x)) > 0) error stop "alog10"

    if (kind(amax1(a, b)) /= 8) error stop "kind(amax1)"
    if (abs(amax1(a, b) - 3.5) > 0) error stop "amax1"
    if (abs(amax1(a, b, x) - max(a, b, x)) > 0) error stop "amax1 3"

    if (kind(amin1(a, b)) /= 8) error stop "kind(amin1)"
    if (abs(amin1(a, b) - 1.25) > 0) error stop "amin1"
    if (abs(amin1(a, b, x) - min(a, b, x)) > 0) error stop "amin1 3"

    if (kind(amod(a, b)) /= 8) error stop "kind(amod)"
    if (abs(amod(a, b) - mod(a, b)) > 0) error stop "amod"
    if (abs(amod(a, b) - 1.0) > 0) error stop "amod value"

    if (kind(cabs(c)) /= 8) error stop "kind(cabs)"
    if (abs(cabs(c) - 5) > 0) error stop "cabs"
    if (abs(cabs(c) - abs(c)) > 0) error stop "cabs abs"

    z = csqrt(c)
    if (kind(csqrt(c)) /= 8) error stop "kind(csqrt)"
    if (abs(z - sqrt(c)) > 0) error stop "csqrt"
    if (abs(real(z) - 2.0) > 1.0e-12) error stop "csqrt real"
    if (abs(aimag(z) - 1.0) > 1.0e-12) error stop "csqrt imag"

    if (kind(csin(c)) /= 8) error stop "kind(csin)"
    if (abs(csin(c) - sin(c)) > 0) error stop "csin"
    if (kind(ccos(c)) /= 8) error stop "kind(ccos)"
    if (abs(ccos(c) - cos(c)) > 0) error stop "ccos"
    if (kind(clog(c)) /= 8) error stop "kind(clog)"
    if (abs(clog(c) - log(c)) > 0) error stop "clog"
    if (kind(cexp(c)) /= 8) error stop "kind(cexp)"
    if (abs(cexp(c) - exp(c)) > 0) error stop "cexp"

    i = ifix(x)
    if (kind(ifix(x)) /= 4) error stop "kind(ifix)"
    if (i /= 2) error stop "ifix"
    if (ifix(-4.23) /= -4) error stop "ifix neg"
    if (ifix(4.23) /= 4) error stop "ifix trunc"
    is = ifix(xs)
    if (any(is /= [1, 4, 9])) error stop "ifix array"

    print *, "ok"
end program
