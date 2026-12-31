! Conversions of constant arrays with an element that does not fit in the
! integer kind. They are done when the program runs, if at all: the value of
! such an element is not specified, but the others are converted.
program array_conversion_overflow_01
    implicit none
    type :: t
        integer(1) :: k(2)
    end type
    real, parameter :: r(3) = [2.75, 300.5, -7.25]
    real(8), parameter :: d(3) = [1.0e3_8, 1.0e4_8, 1.0e5_8]
    complex, parameter :: c(2) = [(1.0e10, 0.0), (5.5, 2.0)]
    integer(1) :: k1(3)
    integer(2) :: k2(3)
    integer :: k4(2)
    type(t) :: x

    ! Not executed
    k1 = 1
    k2 = 2
    k4 = 4
    if (size(k1) == 4) k1 = r
    if (size(k2) == 4) k2 = d
    if (size(k4) == 4) k4 = c
    if (any(k1 /= 1) .or. any(k2 /= 2) .or. any(k4 /= 4)) error stop 1

    k1 = r
    if (k1(1) /= 2 .or. k1(3) /= -7) error stop 2
    k2 = d
    if (k2(1) /= 1000 .or. k2(2) /= 10000) error stop 3
    k4 = c
    if (k4(2) /= 5) error stop 4
    k1(1:2) = c
    if (k1(2) /= 5) error stop 5
    k1(2:3) = r(2:3)
    if (k1(3) /= -7) error stop 6
    x%k = r(1:2)
    if (x%k(1) /= 2) error stop 7
    ! In range after truncation
    k1 = [127.75, -128.75, -0.5]
    if (any(k1 /= [127, -128, 0])) error stop 8
    print *, "ok"
end program
