! Division by a constant must round like any other division when fast-math is
! off: x*(1/c) is not x/c, unless 1/c is exact.
program div_by_constant_01
    implicit none
    integer, parameter :: sp = kind(1.0), dp = kind(1.0d0)
    real(sp), parameter :: c4 = 3969.0_sp
    real(dp), parameter :: c8 = 49.0_dp
    real(sp), volatile :: v4
    real(dp), volatile :: v8
    real(sp) :: x4(200)
    real(dp) :: x8(200)
    integer :: i

    v4 = c4
    v8 = c8
    do i = 1, 200
        x4(i) = real(i, sp) / c4
        x8(i) = real(i, dp) / c8
    end do
    do i = 1, 200
        if (x4(i) /= real(i, sp) / v4) error stop 1
        if (x8(i) /= real(i, dp) / v8) error stop 2
    end do
    ! 49*(1/49) is 1 - epsilon/2
    if (x8(49) /= 1.0_dp) error stop 3

    ! A whole array, and a divisor with an exact reciprocal
    x4 = x4 / 3.0_sp
    v4 = 3.0_sp
    do i = 1, 200
        if (x4(i) /= (real(i, sp) / c4) / v4) error stop 4
    end do
    if (real(size(x8), dp) / 8.0_dp /= 25.0_dp) error stop 5
    print *, "ok"
end program
