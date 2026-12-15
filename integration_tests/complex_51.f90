! Intrinsics on complex(4) values call C runtime functions that take and return
! float complex. The imaginary part was lost on Linux AArch64.
program complex_51
    implicit none
    complex(4) :: d, e
    real(4), parameter :: tol = 1.0e-5

    d = cmplx(0.5, 0.25, 4)

    e = exp(d)
    if (abs(real(e) - 1.597467) > tol) error stop 1
    if (abs(aimag(e) - 0.407900) > tol) error stop 2

    e = sin(d)
    if (abs(real(e) - 0.494486) > tol) error stop 3
    if (abs(aimag(e) - 0.221688) > tol) error stop 4

    e = cos(d)
    if (abs(real(e) - 0.905150) > tol) error stop 5
    if (abs(aimag(e) + 0.121109) > tol) error stop 6

    e = sqrt(d)
    if (abs(real(e) - 0.727673) > tol) error stop 7
    if (abs(aimag(e) - 0.171780) > tol) error stop 8

    e = log(d)
    if (abs(real(e) + 0.581575) > tol) error stop 9
    if (abs(aimag(e) - 0.463648) > tol) error stop 10

    e = d ** 2.5
    if (abs(real(e) - 0.093494) > tol) error stop 11
    if (abs(aimag(e) - 0.214127) > tol) error stop 12
end program complex_51
