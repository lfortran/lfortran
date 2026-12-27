! A pure procedure may define a target whose address a VALUE dummy argument holds,
! so a target in parentheses is copied for it
module parenthesized_argument_11_mod
    implicit none
    type :: address_t
        integer, pointer :: p => null()
        integer, pointer :: q(:) => null()
    end type
    type :: nested_t
        type(address_t) :: a
    end type
contains
    pure integer function scalar(x, h)
        integer, intent(in) :: x
        type(address_t), value :: h
        h%p = 99
        scalar = x
    end function

    pure integer function array(x, h)
        integer, intent(in) :: x(:)
        type(nested_t), value :: h
        h%a%q = 99
        array = sum(x)
    end function

    pure subroutine store(x, h)
        integer, intent(in) :: x
        type(address_t), value :: h
        h%p = 99
        h%q(1) = x
    end subroutine

    elemental subroutine store_each(x, h, i)
        integer, intent(in) :: x, i
        type(address_t), value :: h
        h%p = 99
        h%q(i) = x
    end subroutine
end module

program parenthesized_argument_11
    use parenthesized_argument_11_mod
    implicit none
    integer, target :: x, y(3), z(3)
    type(address_t) :: h
    type(nested_t) :: n
    x = 1
    y = [1, 2, 3]
    z = 0
    h%p => x
    h%q => z
    if (scalar((x), h) /= 1) error stop 1
    if (x /= 99) error stop 2
    n%a%q => y
    if (array((y), n) /= 6) error stop 3
    if (any(y /= 99)) error stop 4
    x = 1
    call store((x), h)
    if (z(1) /= 1) error stop 5
    x = 2
    call store_each((x), h, [1, 2, 3])
    if (any(z /= 2)) error stop 6
    print *, "ok"
end program
