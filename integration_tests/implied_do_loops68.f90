! Array reductions whose argument depends on the implied-do variable in the
! initializer of a named constant (#20861)
program implied_do_loops68
    implicit none
    integer :: k
    integer, parameter :: v(4) = [10, 20, 30, 40]
    integer, parameter :: d1(*) = [(sum([k, k]), k = 1, 3)]
    integer, parameter :: d2(*) = [(product([k, k]), k = 1, 3)]
    integer, parameter :: d3(*) = [(maxval([k, 2]), k = 1, 3)]
    integer, parameter :: d4(*) = [(count([k, 2] > 1), k = 1, 3)]
    integer, parameter :: d5(*) = [(dot_product([k, k], [1, 1]), k = 1, 3)]
    integer, parameter :: d6(*) = [(sum(v(1:k)), k = 1, 3)]
    integer, parameter :: d7(*) = [(sum(v * k), k = 1, 3)]
    integer, parameter :: d8(3) = [(minval([k, 2]) + 1, k = 1, 3)]
    real, parameter :: r1(*) = [(sum([real(k), 0.5]), k = 1, 2)]
    if (size(d1) /= 3) error stop 1
    if (any(d1 /= [2, 4, 6])) error stop 2
    if (size(d2) /= 3) error stop 3
    if (any(d2 /= [1, 4, 9])) error stop 4
    if (size(d3) /= 3) error stop 5
    if (any(d3 /= [2, 2, 3])) error stop 6
    if (size(d4) /= 3) error stop 7
    if (any(d4 /= [1, 2, 2])) error stop 8
    if (size(d5) /= 3) error stop 9
    if (any(d5 /= [2, 4, 6])) error stop 10
    if (size(d6) /= 3) error stop 11
    if (any(d6 /= [10, 30, 60])) error stop 12
    if (size(d7) /= 3) error stop 13
    if (any(d7 /= [100, 200, 300])) error stop 14
    if (any(d8 /= [2, 3, 3])) error stop 15
    if (size(r1) /= 2) error stop 16
    if (any(abs(r1 - [1.5, 2.5]) > 1.0e-6)) error stop 17
    print *, d1, d2, d3, d4, d5, d6, d7, d8, r1
end program
