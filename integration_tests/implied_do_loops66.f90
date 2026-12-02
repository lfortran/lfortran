program implied_do_loops66
    ! An implied-do whose item is an array with a size that depends on the
    ! loop variable: the size of the constructor is the sum of the sizes
    implicit none
    type :: t
        integer, allocatable :: a(:)
    end type
    integer :: i, j, a(5)
    type(t) :: q(2)
    character(len=40) :: buf

    a = [1, 2, 3, 4, 5]
    if (size([(a(i:3), i = 1, 5)]) /= 6) error stop 1
    call check([(a(i:3), i = 1, 5)], [1, 2, 3, 2, 3, 3], 2)
    call check([(a(i:1:-1), i = 1, 3)], [1, 2, 1, 3, 2, 1], 3)

    if (size([(f(i), i = 1, 3)]) /= 6) error stop 4
    call check([(f(i), i = 1, 3)], [-1, -2, -2, -3, -3, -3], 5)
    call check([((j, j = 1, 2), f(i), i = 1, 3)], &
        [1, 2, -1, 1, 2, -2, -2, 1, 2, -3, -3, -3], 6)
    call check([(0, f(i), i = 1, 3)], [0, -1, 0, -2, -2, 0, -3, -3, -3], 7)
    call check([((a(j:i), j = 1, i), i = 1, 3)], [1, 1, 2, 2, 1, 2, 3, 2, 3, 3], 8)

    allocate(q(1)%a(2), q(2)%a(1))
    q(1)%a = 1
    q(2)%a = 2
    call check([(q(i)%a, i = 1, 2)], [1, 1, 2], 9)

    buf = ""
    write(buf, "(*(i0,1x))") (q(i)%a, i = 1, 2)
    if (trim(buf) /= "1 1 2") error stop 10
    buf = ""
    write(buf, "(*(i0,1x))") (a(i:3), i = 1, 5)
    if (trim(buf) /= "1 2 3 2 3 3") error stop 11

    ! k is not elemental: its result is not the size of its argument
    call check([(k(a(1:i)), i = 1, 3)], [1, 1, 3, 3, 3, 3, 6, 6, 6, 6, 6, 6], 12)
    call check([(k(a(1:2)), i = 1, 2)], [3, 3, 3, 3, 3, 3, 3, 3], 13)
contains
    function f(n) result(r)
        integer, intent(in) :: n
        integer, allocatable :: r(:)
        allocate(r(n))
        r = -n
    end function

    function k(v) result(r)
        integer, intent(in) :: v(:)
        integer, allocatable :: r(:)
        allocate(r(2 * size(v)))
        r = sum(v)
    end function

    subroutine check(x, expected, code)
        integer, intent(in) :: x(:), expected(:), code
        if (size(x) /= size(expected)) error stop code
        if (any(x /= expected)) error stop code
    end subroutine
end program
