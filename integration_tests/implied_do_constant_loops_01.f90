! Constant array constructors with two implied do loops beside each other in
! an outer loop, where the loops have different variables
module implied_do_constant_loops_01_mod
    implicit none
    integer, private :: i, j, k, l
    integer, parameter :: beside(8) = [((100 * i, j=1, 2), (10 * k, k=3, 4), i=1, 2)]
    integer, parameter :: deeper(8) = &
        [((-i, j=1, i), ((k * l, k=1, 2), l=5, 6 - i), i=1, 2), -7, -8, -9]
    real, parameter :: bounds(6) = [((0.5 * j, j=1, i), (2.0 * k, k=i, 2), i=1, 2)]
    logical, save :: flags(6) = [((j == i, j=1, 2), (k > 2, k=3, 3), i=1, 2)]
    integer, parameter :: same(6) = [((i + j, j=1, 2), (i * j, j=7, 7), i=1, 2)]
end module

program implied_do_constant_loops_01
    use implied_do_constant_loops_01_mod
    implicit none
    if (any(beside /= [100, 100, 30, 40, 200, 200, 30, 40])) error stop 1
    if (any(deeper /= [-1, 5, 10, -2, -2, -7, -8, -9])) error stop 2
    if (any(abs(bounds - [0.5, 2.0, 4.0, 0.5, 1.0, 4.0]) > 1e-6)) error stop 3
    if (any(flags .neqv. [.true., .false., .true., .false., .true., .true.])) error stop 4
    if (any(same /= [2, 3, 7, 3, 4, 14])) error stop 5
end program
