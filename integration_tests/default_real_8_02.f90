! Omitting -fdefault-real-8 leaves the default real kind at 4. The same
! program is also compiled with only -fdefault-double-8, which must be
! accepted and must not change these kinds.
program default_real_8_02
    implicit none
    real :: r
    double precision :: d
    complex :: c
    integer :: i
    integer, parameter :: sr6 = selected_real_kind(6)
    integer, parameter :: sr15 = selected_real_kind(15)

    if (kind(0.0) /= 4) error stop "kind(0.0)"
    if (kind(1.0) /= 4) error stop "kind(1.0)"
    if (kind(1.e0) /= 4) error stop "kind(1.e0)"
    if (kind(1.d0) /= 8) error stop "kind(1.d0)"
    if (kind(1.0d0) /= 8) error stop "kind(1.0d0)"
    if (kind(r) /= 4) error stop "real"
    if (kind(d) /= 8) error stop "double precision"
    if (kind(c) /= 4) error stop "complex"
    if (kind((1, 2)) /= 4) error stop "(1, 2)"
    if (kind(real(1)) /= 4) error stop "real(1)"
    if (kind(real(1.0d0)) /= 4) error stop "real(double)"
    if (kind(cmplx(1)) /= 4) error stop "cmplx(1)"
    if (kind(cmplx(1.0d0)) /= 4) error stop "cmplx(double)"
    if (kind(float(1)) /= 4) error stop "float(1)"
    if (kind(dble(1)) /= 8) error stop "dble(1)"
    if (kind(i) /= 4) error stop "integer"
    if (sr6 /= 4) error stop "selected_real_kind(6)"
    if (sr15 /= 8) error stop "selected_real_kind(15)"
    r = 1.0
    d = 1.0d0
    if (abs(r + 1.0 - 2.0) > 1.0e-6) error stop "sum"
    if (abs(d + 1.0d0 - 2.0d0) > 1.0d-12) error stop "dsum"
    print *, "ok"
end program
