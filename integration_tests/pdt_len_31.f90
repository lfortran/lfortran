! x = f(x) for a non-allocatable len PDT, where the function result len is
! taken from the argument (10.2.1.3: the expression is evaluated before the
! variable is defined, so aliasing must not corrupt the result). Also
! elementwise y = f(y) on arrays, and an elemental function result assigned
! back to its own argument array.
module pdt_len_31_m
    implicit none

    type :: ring(n)
        integer, len :: n
        integer :: v(n)
    end type

contains

    integer function rt(i)
        integer, intent(in) :: i
        rt = i + command_argument_count()
    end function

    function rotate(x) result(r)
        type(ring(*)), intent(in) :: x
        type(ring(x%n)) :: r
        r%v(1:x%n - 1) = x%v(2:x%n)
        r%v(x%n) = x%v(1)
    end function

    elemental function negate(x) result(r)
        type(ring(*)), intent(in) :: x
        type(ring(x%n)) :: r
        r%v = -x%v(x%n:1:-1)
    end function

    subroutine run(n)
        integer, intent(in) :: n
        type(ring(n)) :: x, a(2)
        integer :: i
        x%v = [(i, i = 1, n)]
        x = rotate(x)
        if (x%v(1) /= 2 .or. x%v(n) /= 1) error stop "run: rotate once"
        x = rotate(rotate(x))
        if (x%v(n) /= 3) error stop "run: rotate thrice"
        a(1)%v = 1
        a(2)%v = [(i, i = 1, n)]
        a = negate(a)
        if (any(a(1)%v /= -1)) error stop "run: negate a(1)"
        if (a(2)%v(1) /= -n .or. a(2)%v(n) /= -1) error stop "run: negate a(2)"
    end subroutine

end module

program pdt_len_31
    use pdt_len_31_m
    implicit none
    type(ring(4)) :: x
    type(ring(3)) :: a(3)
    integer :: i

    x%v = [10, 20, 30, 40]
    x = rotate(x)
    if (any(x%v /= [20, 30, 40, 10])) error stop "x = rotate(x)"
    do i = 1, 3
        a(i)%v = [i, 2 * i, 3 * i]
    end do
    a = negate(a)
    if (any(a(2)%v /= [-6, -4, -2])) error stop "a = negate(a)"
    a(2:3) = negate(a(1:2))
    if (any(a(3)%v /= [2, 4, 6])) error stop "a(2:3) = negate(a(1:2)) a(3)"
    if (any(a(2)%v /= [1, 2, 3])) error stop "a(2:3) = negate(a(1:2)) a(2)"

    call run(rt(3))
    call run(rt(8))
    print *, "ok"
end program
