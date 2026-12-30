program intrinsics_anint_half_01
    ! anint, nint and their specific names round to the nearest whole number:
    ! the last value below 0.5 goes to 0, and a whole number stays as it is
    ! where adding 0.5 to it is not exact
    implicit none
    integer, parameter :: dp = kind(1.0d0)
    real(dp) :: d(8), rd(8)
    real :: s(8), rs(8)
    integer :: i

    d(1) = nearest(0.5_dp, -1.0_dp)
    d(2) = 0.5_dp
    d(3) = nearest(0.5_dp, 1.0_dp)
    d(4) = 2.0_dp**52 + 1
    d(5) = 2.0_dp**53 - 1
    d(6) = 2.0_dp**51 + 0.5_dp
    d(7) = nearest(3.5_dp, -1.0_dp)
    d(8) = 0.0_dp
    rd = [0.0_dp, 1.0_dp, 1.0_dp, 4503599627370497.0_dp, 9007199254740991.0_dp, &
        2251799813685249.0_dp, 3.0_dp, 0.0_dp]

    s(1) = nearest(0.5, -1.0)
    s(2) = 0.5
    s(3) = nearest(0.5, 1.0)
    s(4) = 2.0**23 + 1
    s(5) = 2.0**24 - 1
    s(6) = 2.0**22 + 0.5
    s(7) = nearest(3.5, -1.0)
    s(8) = 0.0
    rs = [0.0, 1.0, 1.0, 8388609.0, 16777215.0, 4194305.0, 3.0, 0.0]

    do i = 1, size(d)
        call check_double(d(i), rd(i))
        call check_double(-d(i), -rd(i))
        call check_single(s(i), rs(i))
        call check_single(-s(i), -rs(i))
    end do

    ! whole arrays
    if (any(anint(d) /= rd)) error stop 1
    if (any(nint(-d, 8) /= -int(rd, 8))) error stop 2
    if (any(anint(s) /= rs)) error stop 3
    if (any(nint(-s) /= -int(rs))) error stop 4
    print *, nint(d(1:3)), nint(s(1:3))

contains

    subroutine check_double(x, r)
        real(dp), intent(in) :: x, r
        if (anint(x) /= r) error stop 11
        if (dnint(x) /= r) error stop 12
        if (nint(x, 8) /= int(r, 8)) error stop 13
        if (abs(r) < 10) then
            if (nint(x) /= int(r)) error stop 14
            if (idnint(x) /= int(r)) error stop 15
            ! distance to the nearest image in a periodic cell
            if (abs(x - idnint(x)) > 0.5_dp) error stop 16
        end if
    end subroutine

    subroutine check_single(x, r)
        real, intent(in) :: x, r
        if (anint(x) /= r) error stop 21
        if (nint(x) /= int(r)) error stop 22
        if (anint(x, dp) /= real(r, dp)) error stop 23
    end subroutine

end program intrinsics_anint_half_01
