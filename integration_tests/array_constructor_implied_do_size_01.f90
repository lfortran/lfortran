! An array constructor with an implied DO that has array items, and with a
! function reference or an array expression beside the loop.
module array_constructor_implied_do_size_01_mod
    implicit none
    type :: t
        integer, allocatable :: v(:)
    end type
contains
    pure function twice(n) result(r)
        integer, intent(in) :: n
        integer :: r(n)
        r = 2*n
    end function

    subroutine check(actual, expected)
        integer, intent(in) :: actual(:), expected(:)
        if (size(actual) /= size(expected)) error stop "size"
        if (any(actual /= expected)) error stop "value"
    end subroutine
end module

program array_constructor_implied_do_size_01
    use array_constructor_implied_do_size_01_mod
    implicit none
    integer :: a(3) = [10, 20, 30], i, j, n = 3
    integer, allocatable :: b(:)
    type(t) :: x(3)

    x(1)%v = [1]
    x(2)%v = [2, 2]
    x(3)%v = [3, 3, 3]

    call check([(a(i:), i = 1, 3), twice(2)], [10, 20, 30, 20, 30, 30, 4, 4])
    call check([(a(1:i), i = 1, 3), twice(2)], [10, 10, 20, 10, 20, 30, 4, 4])
    call check([twice(2), (a(i:n), i = 1, n + 2)], [4, 4, 10, 20, 30, 20, 30, 30])
    call check([(x(i)%v, i = 1, 3), abs(a(2:))], [1, 2, 2, 3, 3, 3, 20, 30])
    call check([(i, x(i)%v, i = 1, 3), twice(1)], [1, 1, 2, 2, 2, 3, 3, 3, 3, 2])
    call check([(twice(i), i = 1, 2), abs(a(3:))], [2, 4, 4, 30])
    b = [(a, i = 1, 2), twice(2)]
    call check(b, [10, 20, 30, 10, 20, 30, 4, 4])
    b = [((a(j:), j = 1, i), i = 1, 2), twice(1)]
    call check(b, [10, 20, 30, 10, 20, 30, 20, 30, 2])
    b = [(a(i:), i = 2, 1), twice(2)]
    call check(b, [4, 4])
end program
