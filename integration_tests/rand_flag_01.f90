program rand_flag_01
    ! rand(0) continues the sequence of random numbers, any other flag
    ! starts a new one
    implicit none
    integer, parameter :: n = 1000
    integer :: i, zero
    real :: first, x(n), y(n)

    zero = 0
    first = rand(7)
    do i = 1, n
        x(i) = rand(zero)
    end do
    if (minval(x) < 0.0 .or. maxval(x) > 1.0) error stop 1
    if (maxval(x) - minval(x) < 0.9) error stop 2
    if (abs(sum(x)/n - 0.5) > 0.1) error stop 3

    ! The same seed gives the same sequence, with and without a flag
    if (rand(7) /= first) error stop 4
    do i = 1, n
        if (mod(i, 2) == 0) then
            y(i) = rand(0)
        else
            y(i) = rand()
        end if
    end do
    if (any(x /= y)) error stop 5
end program rand_flag_01
