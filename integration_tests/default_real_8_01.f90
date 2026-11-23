! Default real becomes kind 8 with -fdefault-real-8. Compile with both
! -fdefault-real-8 and -fdefault-double-8 so gfortran keeps double precision
! at kind 8. LFortran has no real kind 16, so -fdefault-real-8 alone also
! leaves double precision at kind 8.
program default_real_8_01
    implicit none
    real :: r
    double precision :: d
    complex :: c
    double complex :: dc
    real(4) :: r4
    real(8) :: r8
    integer :: i
    real, allocatable :: ar
    integer, parameter :: sr6 = selected_real_kind(6)
    integer, parameter :: sr15 = selected_real_kind(15)
    double precision :: y

    if (kind(0.0) /= 8) error stop "kind(0.0)"
    if (kind(1.0) /= 8) error stop "kind(1.0)"
    if (kind(1.e0) /= 8) error stop "kind(1.e0)"
    if (kind(r) /= 8) error stop "real"
    if (kind(c) /= 8) error stop "complex"
    if (kind((1, 2)) /= 8) error stop "(1, 2)"
    if (kind((1.0, 2.0)) /= 8) error stop "(1.0, 2.0)"
    if (kind((1.0_4, 2)) /= 4) error stop "(1.0_4, 2)"
    if (kind(cmplx(1)) /= 8) error stop "cmplx(1)"
    if (kind(cmplx(1.0d0)) /= 8) error stop "cmplx(1.0d0)"
    if (kind(real(1)) /= 8) error stop "real(1)"
    if (kind(real(1.0d0)) /= 8) error stop "real(1.0d0)"
    if (kind(float(1)) /= 8) error stop "float(1)"
    if (kind(1.d0) /= 8) error stop "kind(1.d0)"
    if (kind(1.0d0) /= 8) error stop "kind(1.0d0)"
    if (kind(d) /= 8) error stop "double precision"
    if (kind(dc) /= 8) error stop "double complex"
    if (kind(dble(1)) /= 8) error stop "dble(1)"
    if (kind(1.0_4) /= 4) error stop "1.0_4"
    if (kind(r4) /= 4) error stop "real(4)"
    if (kind(1.0_8) /= 8) error stop "1.0_8"
    if (kind(r8) /= 8) error stop "real(8)"
    if (kind(i) /= 4) error stop "integer"
    if (sr6 /= 4) error stop "selected_real_kind(6)"
    if (sr15 /= 8) error stop "selected_real_kind(15)"

    y = 2.0d0
    if (kind(sngl(y)) /= 8) error stop "sngl"
    r = 1.0
    d = 1.0d0
    if (abs(r + 1.0 - 2.0) > 1.0e-12) error stop "sum"
    if (abs(d + 1.0d0 - 2.0d0) > 1.0d-12) error stop "dsum"
    c = (1.0, 2.0)
    if (abs(real(c) - 1.0) > 1.0e-12) error stop "complex real part"
    if (abs(aimag(c) - 2.0) > 1.0e-12) error stop "complex imag part"
    if (kind(aimag((1.0, 2.0))) /= 8) error stop "aimag"

    allocate(real :: ar)
    if (kind(ar) /= 8) error stop "allocate(real)"
    if (kind(rf()) /= 8) error stop "real function"
    if (kind(df()) /= 8) error stop "double precision function"
    call check_implicit()
    print *, "ok"
contains
    real function rf()
        rf = 1.0
    end function

    double precision function df()
        df = 1.0d0
    end function

    subroutine check_implicit()
        implicit real (a, c-h, o-z)
        implicit double precision (b)
        a = 1.0
        b = 1.0d0
        if (kind(a) /= 8) error stop "implicit real"
        if (kind(b) /= 8) error stop "implicit double"
        if (kind(3.5) /= 8) error stop "implicit literal"
    end subroutine
end program
