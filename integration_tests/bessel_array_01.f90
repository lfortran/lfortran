! The transformational form bessel_jn(n1, n2, x), and the same for bessel_yn,
! gives the functions of all orders from n1 to n2 (#17977).
module bessel_array_01_mod
    implicit none
    integer :: calls = 0
contains
    real(8) function count_calls(x) result(r)
        real(8), intent(in) :: x
        calls = calls + 1
        r = x
    end function

    subroutine check_all(v, first, x, code)
        real(8), intent(in) :: v(:), x
        integer, intent(in) :: first, code
        integer :: k
        do k = 1, size(v)
            if (abs(v(k) - bessel_jn(first + k - 1, x)) > 1d-13) error stop code
        end do
    end subroutine
end module

program bessel_array_01
    use bessel_array_01_mod
    implicit none
    real, parameter :: c(3) = bessel_jn(1, 3, 0.5)
    real, parameter :: none(0) = bessel_jn(3, 2, 1.5)
    integer, parameter :: n_none = size(bessel_yn(9, 0, 1.5))
    real(8) :: row(2, 0:6), x
    real(8), allocatable :: r(:)
    real :: s(2)
    integer :: lo, hi, k
    integer(8) :: lo8

    if (abs(c(1) - 0.242268458) > 1e-6) error stop 1
    if (abs(c(2) - 0.0306040235) > 1e-6) error stop 2
    if (abs(c(3) - 0.00256372988) > 1e-6) error stop 3
    s = bessel_yn(1, 2, 0.5)
    if (abs(s(1) + 1.47147238) > 1e-5) error stop 4
    if (abs(s(2) + 5.44137096) > 1e-5) error stop 5

    ! Orders and argument known only at run time
    lo = 0
    hi = 6
    x = 2.25d0
    row = -7
    row(2, :) = bessel_jn(lo, hi, x)
    call check_all(row(2, :), 0, x, 6)
    if (any(row(1, :) /= -7)) error stop 7

    allocate(r(4))
    r = bessel_yn(n2=5, n1=2, x=x)
    do k = 2, 5
        if (abs(r(k - 1) - bessel_yn(k, x)) > 1d-11) error stop 8
    end do
    r(1:4) = 1 + 2*bessel_jn(lo + 1, 4, x)
    call check_all((r - 1)/2, 1, x, 9)

    ! In an expression, as an argument, and of size one and zero
    if (size(bessel_jn(lo, hi, x)) /= 7) error stop 10
    if (abs(sum(bessel_jn(lo, hi, x)) - sum(row(2, :))) > 1d-13) error stop 11
    call check_all(bessel_jn(3, hi, x), 3, x, 12)
    if (size(bessel_jn(hi, hi, x)) /= 1) error stop 13
    if (size(bessel_jn(hi, lo, x)) /= 0) error stop 14
    if (size(bessel_yn(3, 2, x)) /= 0) error stop 15
    if (size(bessel_jn(3, 2, 1.0)) /= 0) error stop 20

    ! Orders of another kind; the argument is evaluated once
    lo8 = 2
    r(1:3) = bessel_jn(lo8, 4_8, x)
    call check_all(r(1:3), 2, x, 16)
    r(1:3) = bessel_jn(lo, 2, count_calls(x))
    call check_all(r(1:3), 0, x, 17)
    if (calls /= 1) error stop 18

    do k = 1, 3
        x = k*0.75d0
        r(:) = bessel_jn(k, k + 3, x)
        call check_all(r, k, x, 19)
    end do

    ! A constant expression in a BLOCK, and many constant orders
    if (size(none) /= 0 .or. n_none /= 0) error stop 21
    block
        real, parameter :: d(2) = bessel_jn(2, 3, 0.5)
        real(8), save :: many(5000)
        if (any(abs(d - c(2:3)) > 1e-7)) error stop 22
        many = bessel_jn(0, 4999, 1.5d0)
        ! The lower orders are 0 with GFortran 16.2, whose recurrence underflows
        if (many(5000) /= 0) error stop 23
    end block
    print *, "ok"
end program
