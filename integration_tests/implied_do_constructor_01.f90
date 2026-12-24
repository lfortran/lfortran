! Array constructors in an implied do loop of another array constructor, with
! a number of elements that depends on the iteration
module implied_do_constructor_01_mod
    implicit none
    integer, private :: i, j
    integer, parameter :: a(3, 2) = reshape([5, 6, 7, 8, 9, 10], [3, 2])
    integer, parameter :: upper(6) = [([(a(i, 1) * a(j, 2), j=i, 3)], i=1, 3)]
    integer, parameter :: mixed(6) = [([i, [(j, j=i, i + 1, 1)]], i=1, 4, 2)]
    integer, parameter :: triangle(2, 3) = &
        transpose(reshape([([([i, j], j=1, i)], i=1, 2)], [3, 2]))
    real, parameter :: typed(3) = [([real :: (j, j=1, i)], i=1, 2)]
    real, parameter :: outer(3) = [real :: ([(j, j=1, i)], i=1, 2)]
    integer(1), parameter :: small(3) = [([(int(i * j, 1), j=1, i)], i=1, 2)]
    integer(8), parameter :: large(3) = &
        [([(int(i, 8) * 10000000000_8 - j, j=1, i)], i=1, 2)]
    integer, parameter :: converted(3) = &
        [integer :: ([(1.5 * j, j=1, i)], i=1, 2)]
    logical, parameter :: flags(3) = [([(j == i, j=1, i)], i=1, 2)]

    ! The same number of elements in every iteration
    integer(1), save :: bytes(6) = [([(int(i + j, 1), j=1, 2)], i=1, 3)]
    integer(8), save :: longs(6) = [([(int(i, 8) * 10000000000_8 + j, j=1, 2)], i=1, 3)]
end module

program implied_do_constructor_01
    use implied_do_constructor_01_mod
    implicit none
    integer :: i, j, n, b(3), pairs(8)
    integer, allocatable :: c(:)
    real, allocatable :: r(:)

    if (any(upper /= [40, 45, 50, 54, 60, 70])) error stop 1
    if (any(mixed /= [1, 1, 2, 3, 3, 4])) error stop 2
    if (any(triangle /= reshape([1, 1, 1, 2, 2, 2], [2, 3]))) error stop 3
    if (any(abs(typed - [1.0, 1.0, 2.0]) > 1e-6)) error stop 4
    if (any(abs(outer - [1.0, 1.0, 2.0]) > 1e-6)) error stop 5
    if (any(flags .neqv. [.true., .false., .true.])) error stop 6
    if (any(bytes /= [2_1, 3_1, 3_1, 4_1, 4_1, 5_1])) error stop 7
    if (any(longs /= [10000000001_8, 10000000002_8, 20000000001_8, &
        20000000002_8, 30000000001_8, 30000000002_8])) error stop 8

    if (any(small /= [1_1, 2_1, 4_1])) error stop 13
    if (any(large /= [9999999999_8, 19999999999_8, 19999999998_8])) error stop 14
    if (any(converted /= [1, 1, 3])) error stop 15
    n = 2
    if (declared_size(n) /= 5) error stop 16

    n = 3
    b = [2, 3, 5]
    if (size([([(b(i) * j, j=i, n)], i=1, n)]) /= 6) error stop 9
    allocate(c(6))
    c = [([(b(i) * j, j=i, n)], i=1, n)]
    if (any(c /= [2, 4, 6, 6, 9, 15])) error stop 10
    allocate(r(6))
    r = [real :: ([(j, j=1, i)], i=1, n)]
    if (any(abs(r - [1.0, 1.0, 2.0, 1.0, 2.0, 3.0]) > 1e-6)) error stop 11
    pairs = [([([i, j], j=1, 2)], i=1, 2)]
    if (any(pairs /= [1, 1, 1, 2, 2, 1, 2, 2])) error stop 12
contains
    ! A specification expression with a type-spec that converts the values
    integer function declared_size(n)
        integer, intent(in) :: n
        integer :: k, l
        integer :: w(sum([integer :: ([(1.5 * l, l=1, k)], k=1, n)]))
        declared_size = size(w)
    end function
end program
