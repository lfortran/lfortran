! An expression passed to a dummy argument with the VALUE attribute: the
! compiler may evaluate it into a temporary first, and the procedure still gets
! its own copy.
module value_attribute_09_m
    implicit none

    type :: point
        integer :: x = 0
        integer :: y = 0
    end type

    integer :: total = 0

contains

    subroutine take(n)
        integer, value :: n
        total = total + n
        n = 0
    end subroutine

    subroutine take_point(p)
        type(point), value :: p
        total = total + 10*p%x + p%y
        p%x = 0
    end subroutine

    subroutine take_both(p, n)
        type(point), value :: p
        integer, value :: n
        total = total + 10*p%x + p%y + n
        p%y = 0
        n = 0
    end subroutine

    integer function twice(n)
        integer, value :: n
        twice = 2*n
        n = 0
    end function

    integer function point_sum(p)
        type(point), value :: p
        point_sum = p%x + p%y
        p%x = 0
    end function

    elemental integer function plus(a, n)
        integer, intent(in) :: a
        integer, value :: n
        plus = a + n
    end function

    elemental subroutine add(a, n)
        integer, intent(inout) :: a
        integer, value :: n
        a = a + n
    end subroutine

    function make_point(x, y) result(p)
        integer, intent(in) :: x, y
        type(point) :: p
        p%x = x
        p%y = y
    end function

    function make_array(n) result(a)
        integer, intent(in) :: n
        integer :: a(n)
        integer :: i
        do i = 1, n
            a(i) = i
        end do
    end function

    subroutine take_shape(a)
        integer, intent(in) :: a(..)
        call take(product(shape(a)))
    end subroutine

    subroutine check(expected, code)
        integer, intent(in) :: expected, code
        if (total /= expected) then
            print *, code, total, expected
            error stop 1
        end if
        total = 0
    end subroutine

end module

program value_attribute_09
    use value_attribute_09_m
    implicit none
    integer :: a(2, 3), v(3), i
    a = reshape([1, 2, 3, 4, 5, 6], [2, 3])

    ! Reductions
    call take(sum(a))
    call check(21, 1)
    call take(maxval(a) + sum(a(1, :)))
    call check(15, 2)
    call take_shape(a)
    call check(6, 3)
    call take(count(a > 2))
    call check(4, 4)

    ! Functions
    call take(twice(sum(a)))
    call check(42, 5)
    call take(sum(make_array(4)))
    call check(10, 6)
    i = twice(sum(make_array(3)))
    if (i /= 12) error stop 2

    ! Values of derived type
    call take_point(point(3, 4))
    call check(34, 7)
    call take_point(make_point(5, 6))
    call check(56, 8)
    call take_both(point(1, 2), sum(a))
    call check(33, 9)
    call take_both(make_point(1, 2), size(make_array(5)))
    call check(17, 10)
    i = point_sum(point(3, 4)) + point_sum(make_point(5, 6))
    if (i /= 18) error stop 3
    if (point_sum(point(sum(a), 1)) /= 22) error stop 4

    ! Elemental procedures
    v = plus([1, 2, 3], sum(a))
    if (any(v /= [22, 23, 24])) error stop 5
    v = plus(v, make_array(3))
    if (any(v /= [23, 25, 27])) error stop 6
    call add(v, sum(a))
    if (any(v /= [44, 46, 48])) error stop 7
    call add(v, make_array(3))
    if (any(v /= [45, 48, 51])) error stop 8
    call add(v, twice(sum(v)))
    if (any(v /= [333, 336, 339])) error stop 9

    ! The variables do not change
    if (sum(a) /= 21) error stop 10
    print *, "ok"
end program
