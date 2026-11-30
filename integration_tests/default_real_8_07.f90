! SNGL of a constant array is a compile-time value. With
! -fdefault-real-8, a default-real parameter array can be initialized
! from sngl of a real(8) parameter array.
program default_real_8_07
    implicit none
    real(8), parameter :: a(2) = [1.0_8, 2.0_8]
    real, parameter :: b(2) = sngl(a)
    if (kind(b) /= kind(1.0)) error stop "kind"
    if (abs(b(1) - 1.0) > 1.0e-6) error stop "b(1)"
    if (abs(b(2) - 2.0) > 1.0e-6) error stop "b(2)"
    print *, "ok"
end program
