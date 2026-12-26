! maxval and minval of real arrays of many sizes, with NaN and infinite elements
! at random places, compared with a loop that skips NaN. A vectorized loop
! handles the elements in up to three parts, depending on the size.
program maxval_nan_02
    use, intrinsic :: ieee_arithmetic, only: ieee_value, ieee_quiet_nan, &
        ieee_positive_inf
    implicit none
    integer, parameter :: dp = kind(1.d0)
    integer :: n, k, i
    real(dp), allocatable :: x(:)
    real, allocatable :: y(:)
    real(dp) :: nan, inf, u

    nan = ieee_value(nan, ieee_quiet_nan)
    inf = ieee_value(inf, ieee_positive_inf)
    do n = 1, 150
        allocate(x(n), y(n))
        do k = 1, 10
            call random_number(x)
            x = x - 0.5_dp
            do i = 1, n
                call random_number(u)
                if (u < 0.09_dp*k) x(i) = nan
                if (u > 0.98_dp) x(i) = sign(inf, x(i))
            end do
            y = real(x)
            if (.not. same(maxval(x), largest(x))) error stop 1
            if (.not. same(minval(x), -largest(-x))) error stop 2
            if (.not. same(maxval(2*abs(x)), largest(2*abs(x)))) error stop 3
            if (.not. same(minval(-abs(x)), -largest(abs(x)))) error stop 4
            if (.not. same(real(maxval(y), dp), largest(real(y, dp)))) error stop 5
            if (.not. same(real(minval(y), dp), -largest(-real(y, dp)))) error stop 6
        end do
        deallocate(x, y)
    end do

contains

    ! Equal, or both NaN
    logical function same(a, b)
        real(dp), intent(in) :: a, b
        same = a == b .or. (a /= a .and. b /= b)
    end function

    real(dp) function largest(x)
        real(dp), intent(in) :: x(:)
        integer :: i
        largest = x(1)
        do i = 2, size(x)
            if (largest /= largest .or. x(i) > largest) largest = x(i)
        end do
    end function

end program
