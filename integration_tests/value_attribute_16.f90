! An elemental procedure gets a copy of each element for a VALUE dummy argument, when
! it is called for the element. An array in parentheses is evaluated before that.
module value_attribute_16_mod
    implicit none
    type :: t
        integer :: n = 0
    end type
    interface assignment(=)
        module procedure assign
    end interface
contains
    elemental subroutine assign(b, a)
        type(t), intent(inout) :: b
        integer, value, intent(in) :: a
        b%n = a
    end subroutine
    elemental subroutine put(b, a)
        integer, intent(out) :: b
        integer, value :: a
        b = a
        a = 0
    end subroutine
    elemental subroutine add(b, a)
        integer, intent(inout) :: b
        integer, value :: a
        b = b + a
    end subroutine
    elemental subroutine add_type(b, a)
        type(t), intent(inout) :: b
        type(t), value :: a
        b%n = b%n + a%n
    end subroutine
    elemental subroutine append(b, a)
        character(2), intent(inout) :: b
        character(2), value :: a
        b = trim(b) // trim(a)
    end subroutine
    elemental integer function next(a)
        integer, value :: a
        a = a + 1
        next = a
    end function
end module

program value_attribute_16
    use value_attribute_16_mod
    implicit none
    integer :: x(4), m(2, 2)
    type(t) :: y(3)
    character(2) :: c(3)

    x = [1, 2, 3, 4]
    call put(x(2:4), (x(1:3)))
    if (any(x /= [1, 1, 2, 3])) error stop 1
    x = [1, 2, 3, 4]
    call put(x(2:4), x(1:3)) ! in array element order
    if (any(x /= 1)) error stop 2
    x = [1, 2, 3, 4]
    call add(x(1:3), (x(3:1:-1)))
    if (any(x(1:3) /= 4)) error stop 3
    x = [1, 2, 3, 4]
    call add(x(1:3), x(3:1:-1))
    if (any(x(1:3) /= [4, 4, 7])) error stop 4
    x = [1, 2, 3, 4]
    x(2:4) = next((x(1:3)))
    if (any(x /= [1, 2, 3, 4])) error stop 5
    if (any(next(x) /= [2, 3, 4, 5]) .or. any(x /= [1, 2, 3, 4])) error stop 6
    m = reshape([1, 2, 3, 4], [2, 2])
    call add(m, (m(2:1:-1, 2:1:-1)))
    if (any(m /= 5)) error stop 7
    y%n = [1, 2, 3]
    call add_type(y, (y(3:1:-1)))
    if (any(y%n /= 4)) error stop 8
    y%n = [1, 2, 3]
    y = y(3:1:-1)%n
    if (any(y%n /= [3, 2, 1])) error stop 10
    y%n = [1, 2, 3]
    call add(y%n, (y(3:1:-1)%n))
    if (any(y%n /= 4)) error stop 11
    c = ["a", "b", "c"]
    call append(c, (c(3:1:-1)))
    if (any(c /= ["ac", "bb", "ca"])) error stop 9
end program
