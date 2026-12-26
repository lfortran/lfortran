! A scalar argument of an elemental procedure that is passed by value has the
! same value for each element of the array arguments, also if the procedure
! changes the variable.
module parenthesized_argument_08_mod
    implicit none
    integer :: k = 3
contains
    elemental subroutine add(a, b)
        integer, intent(in) :: a
        integer, intent(inout) :: b
        b = b + a
    end subroutine

    impure elemental subroutine add_and_count(a, b)
        integer, intent(in) :: a
        integer, intent(inout) :: b
        b = b + a
        k = k + 1
    end subroutine

    impure elemental subroutine set_value(a, b)
        integer, value :: a
        integer, intent(out) :: b
        b = a
        k = k + 1
    end subroutine

    impure elemental subroutine set_optional(a, b)
        integer, value, optional :: a
        integer, intent(out) :: b
        b = -1
        if (present(a)) b = a
    end subroutine

    impure elemental integer function sum_and_count(a, b) result(r)
        integer, intent(in) :: a, b
        k = k + 1
        r = a + b
    end function

    elemental subroutine prefix(a, b)
        character(*), intent(in) :: a
        character(*), intent(inout) :: b
        b = a(1:1) // b(1:1)
    end subroutine

    subroutine forward(b, a)
        integer, intent(out) :: b(:)
        integer, intent(in), optional :: a
        call set_optional(a, b)
    end subroutine
end module

program parenthesized_argument_08
    use parenthesized_argument_08_mod
    implicit none
    integer :: x(4)
    character(2) :: c(3) = ["ab", "cd", "ef"]
    x = [1, 2, 3, 4]
    call add((x(2)), x)
    if (any(x /= [3, 4, 5, 6])) error stop 1
    x = [1, 2, 3, 4]
    call add(+x(1), x)
    if (any(x /= [2, 3, 4, 5])) error stop 2
    x = [1, 2, 3, 4]
    call add(x(1) + 0, x)
    if (any(x /= [2, 3, 4, 5])) error stop 3
    x = 0
    call add_and_count((k), x)
    if (any(x /= 3) .or. k /= 7) error stop 4
    x = 1
    x = sum_and_count((k), x)
    if (any(x /= 8) .or. k /= 11) error stop 5
    call set_value(k, x)
    if (any(x /= 11) .or. k /= 15) error stop 6
    call set_value((k), x)
    if (any(x /= 15)) error stop 7
    call forward(x)
    if (any(x /= -1)) error stop 8
    call forward(x, 5)
    if (any(x /= 5)) error stop 9
    call prefix((c(1)), c)
    if (any(c /= ["aa", "ac", "ae"])) error stop 10
    print *, "ok"
end program
