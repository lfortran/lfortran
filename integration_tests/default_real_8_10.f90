! CMPLX of a runtime integer uses the result kind. With
! -fdefault-real-8 that is real kind 8, so an integer above 2**24
! is not rounded through real kind 4.
program default_real_8_10
    implicit none
    integer :: n

    n = 16777217
    if (abs(real(cmplx(n)) - 16777217.0) > 0.1) error stop "cmplx(n)"
    if (abs(real(cmplx(n, 0)) - 16777217.0) > 0.1) error stop "cmplx(n, 0)"
    if (abs(aimag(cmplx(0, n)) - 16777217.0) > 0.1) error stop "cmplx(0, n)"
    if (abs(aimag(cmplx(0.0, n)) - 16777217.0) > 0.1) error stop "cmplx(0.0, n)"
    if (abs(real(cmplx(16777217)) - 16777217.0) > 0.1) error stop "constant"
    print *, "ok"
end program
