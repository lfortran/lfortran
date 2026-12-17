! Array reductions of the implied-do variable in named constant
! initializers: sections, masks, logical results and loop forms (#20861),
! and zero-size array values
program implied_do_loops67
    implicit none
    integer :: i, j, k
    integer, parameter :: v(4) = [10, 20, 30, 40]
    integer, parameter :: w(0:3) = [1, 2, 3, 4]
    integer, parameter :: m(2, 3) = reshape([1, 2, 3, 4, 5, 6], [2, 3])
    integer, parameter :: e1(*) = [(sum(w(0:k)), k = 0, 3)]
    integer, parameter :: e2(*) = [(sum(m(k, :)), k = 1, 2)]
    integer, parameter :: e3(*) = [(sum(m(1:2, 1:k)), k = 1, 3)]
    integer, parameter :: e4(*) = [(sum(v(k:1:-1)), k = 1, 4)]
    integer, parameter :: e5(*) = [(sum(v(1:4:k)), k = 1, 3)]
    integer, parameter :: e6(*) = [(sum(v, mask=v > 10*k), k = 0, 4)]
    integer, parameter :: e7(*) = [((sum([i, j, 10]), i = 1, 2), j = 1, 3)]
    integer, parameter :: e8(*) = [integer :: (sum([k, k]), k = 1, 0)]
    integer, parameter :: e9(*) = [(sum([k, 1]), k = 3, 1, -1)]
    integer, parameter :: e10(*) = [(sum([k, 2*k], dim=1), k = 1, 5, 2)]
    integer, parameter :: e11(*) = [(maxval(m(:, k)), k = 1, 3)]
    integer, parameter :: z1(*) = [integer :: (v(2:1), k = 1, 2)]
    integer, parameter :: z2(*) = [(k, v(3:2), k = 1, 3)]
    logical, parameter :: l1(*) = [(any([k, 2] > 2), k = 1, 3)]
    logical, parameter :: l2(*) = [(all([k, 2] >= 2), k = 1, 3)]
    if (size(e1) /= 4) error stop 1
    if (any(e1 /= [1, 3, 6, 10])) error stop 2
    if (size(e2) /= 2) error stop 3
    if (any(e2 /= [9, 12])) error stop 4
    if (size(e3) /= 3) error stop 5
    if (any(e3 /= [3, 10, 21])) error stop 6
    if (size(e4) /= 4) error stop 7
    if (any(e4 /= [10, 30, 60, 100])) error stop 8
    if (size(e5) /= 3) error stop 9
    if (any(e5 /= [100, 40, 50])) error stop 10
    if (size(e6) /= 5) error stop 11
    if (any(e6 /= [100, 90, 70, 40, 0])) error stop 12
    if (size(e7) /= 6) error stop 13
    if (any(e7 /= [12, 13, 13, 14, 14, 15])) error stop 14
    if (size(e8) /= 0) error stop 15
    if (size(e9) /= 3) error stop 16
    if (any(e9 /= [4, 3, 2])) error stop 17
    if (size(e10) /= 3) error stop 18
    if (any(e10 /= [3, 9, 15])) error stop 19
    if (size(e11) /= 3) error stop 20
    if (any(e11 /= [2, 4, 6])) error stop 21
    if (size(l1) /= 3) error stop 22
    if (any(l1 .neqv. [.false., .false., .true.])) error stop 23
    if (size(l2) /= 3) error stop 24
    if (any(l2 .neqv. [.false., .true., .true.])) error stop 25
    if (size(z1) /= 0) error stop 26
    if (size(z2) /= 3) error stop 27
    if (any(z2 /= [1, 2, 3])) error stop 28
    print *, e1, e2, e3, e4, e5, e6, e7, e9, e10, e11
    print *, l1, l2
end program
