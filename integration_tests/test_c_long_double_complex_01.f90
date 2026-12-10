program test_c_long_double_complex_01
    use iso_c_binding, only: c_long_double, c_long_double_complex, c_sizeof
    implicit none

    real(c_long_double) :: r
    complex(c_long_double_complex) :: z, w

    if (c_long_double < 0) error stop 1
    if (c_long_double_complex /= c_long_double) error stop 2
    if (kind(z) /= c_long_double_complex) error stop 3
    if (kind(z) /= c_long_double) error stop 4

    z = (1.5_c_long_double, -2.5_c_long_double)
    w = cmplx(0.5_c_long_double, 1.5_c_long_double, kind=c_long_double_complex)
    w = z + w
    if (real(w, c_long_double) /= 2.0_c_long_double) error stop 5
    if (aimag(w) /= -1.0_c_long_double) error stop 6

    w = z * z
    if (real(w, c_long_double) /= -4.0_c_long_double) error stop 7
    if (aimag(w) /= -7.5_c_long_double) error stop 8

    if (c_sizeof(z) /= 2 * c_sizeof(r)) error stop 9
    if (storage_size(z) /= 2 * storage_size(r)) error stop 10

    print *, c_long_double, c_long_double_complex, real(w, c_long_double), aimag(w)
end program
