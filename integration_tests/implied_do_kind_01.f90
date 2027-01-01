! The values of an implied do loop in a constant expression are stored with
! the kind of the loop's items
module implied_do_kind_01_m
    implicit none
    integer :: i, j
    integer(8) :: n8
    integer(8), parameter :: big = 10000000000_8
    integer(8), parameter :: low(2, 3) = reshape([1_8, 2_8, 3_8, 4_8, 5_8, 6_8], [2, 3])
    integer(8), parameter :: wide(4) = [big, 2_8, -big, 4_8]
    integer(2), parameter :: none(0) = [integer(2) ::]

    ! Initial values of variables
    integer(1), save :: a1(3) = [(int(-i, 1), i = 1, 3)]
    integer(2), save :: a2(3) = [(int(100*i, 2), i = 1, 3)]
    integer(4), save :: a4(3) = [(int(i, 4), i = 1, 3)]
    integer(8), save :: a8(3) = [(int(i, 8), i = 1, 3)]
    integer(8), save :: down(3) = [(i*big, i = 3, 1, -1)]
    logical(1), save :: l1(3) = [(logical(i > 1, 1), i = 1, 3)]
    logical(8), save :: l8(3) = [(logical(i > 1, 8), i = 1, 3)]
    real(8), save :: r8(3) = [(real(i, 8)/4, i = 1, 3)]
    complex(8), save :: c8(2) = [(cmplx(i, -i, 8), i = 1, 2)]

    ! Named constants, also of nested loops, several items and arrays
    integer(1), parameter :: p1(5) = [0_1, (int(2*i, 1), i = 1, 3), 9_1]
    integer(8), parameter :: p8(3) = [(n8, n8 = 1, 3)]
    integer(8), parameter :: edge(2) = [(huge(1_8) - i, i = 0, 1)]
    integer(2), parameter :: pair(4) = [(int(i, 2), int(-i, 2), i = 1, 2)]
    integer(8), parameter :: nest(3) = [((i*big + j, j = 1, i), i = 1, 2)]
    integer(8), parameter :: items(4) = [(wide(1:2), i = 1, 2)]
    integer(8), parameter :: sums(3) = [(sum(low(:, i))*big, i = 1, 3)]
    integer(2), parameter :: skip(2) = [(none, int(i, 2), i = 1, 2)]
    integer(8), parameter :: grid(2, 2) = reshape([(i*big, i = 1, 4)], [2, 2])

    type :: t
        integer(8) :: v(3) = [(i*big, i = 1, 3)]
        integer(1) :: w(3) = [(int(i, 1), i = 1, 3)]
    end type
end module

program implied_do_kind_01
    use implied_do_kind_01_m
    implicit none
    type(t) :: x
    integer :: k

    if (any(a1 /= [-1_1, -2_1, -3_1])) error stop 1
    if (any(a2 /= [100_2, 200_2, 300_2])) error stop 2
    if (any(a4 /= [1, 2, 3])) error stop 3
    if (any(a8 /= [1_8, 2_8, 3_8])) error stop 4
    if (any(down /= [3*big, 2*big, big])) error stop 5
    if (l1(1) .or. .not. l1(2) .or. .not. l1(3)) error stop 6
    if (l8(1) .or. .not. l8(2) .or. .not. l8(3)) error stop 7
    if (any(r8 /= [0.25d0, 0.5d0, 0.75d0])) error stop 8
    if (any(c8 /= [(1d0, -1d0), (2d0, -2d0)])) error stop 9

    if (any(p1 /= [0_1, 2_1, 4_1, 6_1, 9_1])) error stop 10
    if (any(p8 /= [1_8, 2_8, 3_8])) error stop 11
    if (edge(1) /= huge(1_8) .or. edge(2) /= huge(1_8) - 1) error stop 12
    if (any(pair /= [1_2, -1_2, 2_2, -2_2])) error stop 13
    if (any(nest /= [big + 1, 2*big + 1, 2*big + 2])) error stop 14
    if (any(items /= [big, 2_8, big, 2_8])) error stop 15
    if (any(sums /= [3*big, 7*big, 11*big])) error stop 16
    if (any(skip /= [1_2, 2_2])) error stop 17
    if (grid(1, 1) /= big .or. grid(2, 1) /= 2*big) error stop 18
    if (grid(1, 2) /= 3*big .or. grid(2, 2) /= 4*big) error stop 19

    if (any(x%v /= [big, 2*big, 3*big])) error stop 20
    if (any(x%w /= [1_1, 2_1, 3_1])) error stop 21

    block
        integer(2), save :: q(3) = [(int(7*k, 2), k = 1, 3)]
        if (any(q /= [7_2, 14_2, 21_2])) error stop 22
    end block
    print *, a8, p8, x%v
end program
