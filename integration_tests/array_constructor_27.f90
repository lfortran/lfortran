program array_constructor_27
    implicit none

    type :: mol_t
        real, allocatable :: xyz(:, :)
        integer, allocatable :: bond(:, :)
    end type

    integer :: b(2, 2), z(4), z5(5), z6(6), z8(8), i
    integer :: c(2, 2, 2), zc(8)
    real :: a(3, 2), a2(3, 2), r6(6), r8(8)
    real, allocatable :: ra(:)
    type(mol_t) :: mol

    ! Rank-2 integer unary minus
    b = reshape([1, 2, 3, 4], [2, 2])
    z = [-b]
    if (any(z /= [-1, -2, -3, -4])) error stop 1

    z5 = [0, -b]
    if (any(z5 /= [0, -1, -2, -3, -4])) error stop 2

    z6 = [1, [-b], 9]
    if (any(z6 /= [1, -1, -2, -3, -4, 9])) error stop 3

    print *, [-b]

    ! Rank-2 real binary ops
    a = reshape([1.0, 2.0, 3.0, 4.0, 5.0, 6.0], [3, 2])
    a2 = reshape([10.0, 20.0, 30.0, 40.0, 50.0, 60.0], [3, 2])

    r6 = [a * 2.0]
    if (any(abs(r6 - [2.0, 4.0, 6.0, 8.0, 10.0, 12.0]) > 1e-6)) error stop 4

    r6 = [a + a2]
    if (any(abs(r6 - [11.0, 22.0, 33.0, 44.0, 55.0, 66.0]) > 1e-6)) error stop 5

    r8 = [1.0, a * 2.0, 3.0]
    if (any(abs(r8 - [1.0, 2.0, 4.0, 6.0, 8.0, 10.0, 12.0, 3.0]) > 1e-6)) error stop 6

    ! Allocatable LHS
    allocate(ra(6))
    ra = [a * 2.0]
    if (size(ra) /= 6 .or. abs(sum(ra) - 42.0) > 1e-6) error stop 7

    ! Rank-3 unary minus and binary op
    c = reshape([1, 2, 3, 4, 5, 6, 7, 8], [2, 2, 2])
    zc = [-c]
    if (any(zc /= [-1, -2, -3, -4, -5, -6, -7, -8])) error stop 7

    zc = [c * 2]
    if (any(zc /= [2, 4, 6, 8, 10, 12, 14, 16])) error stop 8

    ! Implied-do loop with rank-2 array expression
    z8 = [(-b, i = 1, 2)]
    if (any(z8 /= [-1, -2, -3, -4, -1, -2, -3, -4])) error stop 9

    z8 = [(b * i, i = 1, 2)]
    if (any(z8 /= [1, 2, 3, 4, 2, 4, 6, 8])) error stop 10

    ! Passing [a * 2.0] and allocatable derived-type component expressions as actual arguments (cjson.f90 pattern)
    if (abs(sum_real_1d([a * 2.0]) - 42.0) > 1e-6) error stop 11

    allocate(mol%xyz(3, 2))
    mol%xyz = a
    if (abs(sum_real_1d([mol%xyz * 2.0]) - 42.0) > 1e-6) error stop 12

    allocate(mol%bond(3, 2))
    mol%bond = reshape([1, 2, 9, 3, 4, 9], [3, 2])
    if (sum_int_1d([mol%bond(1:2, :) - 1]) /= 6) error stop 13

    print *, "ok"

contains

    pure real function sum_real_1d(arr)
        real, intent(in) :: arr(:)
        sum_real_1d = sum(arr)
    end function

    pure integer function sum_int_1d(arr)
        integer, intent(in) :: arr(:)
        sum_int_1d = sum(arr)
    end function

end program
