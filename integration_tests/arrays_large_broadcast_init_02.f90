program arrays_large_broadcast_init_02
    implicit none
    integer, parameter :: m = 1000
    integer :: z(m) = 7
    real :: r(m) = 1.5
    integer :: x(m) = 0

    if (z(1) /= 7 .or. z(m) /= 7) error stop 1
    if (r(1) /= 1.5 .or. r(m) /= 1.5) error stop 2
    if (x(1) /= 0 .or. x(m) /= 0) error stop 3
end program arrays_large_broadcast_init_02
