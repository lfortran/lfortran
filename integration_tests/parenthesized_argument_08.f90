! A scalar argument of an elemental procedure that is passed by value has the
! same value for each element of the array arguments, also if the procedure
! changes the variable.
module parenthesized_argument_08_mod
    implicit none
    integer :: k = 3
    type :: t
        integer :: n
    end type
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

    elemental integer function scaled_sum(a, b) result(r)
        integer, intent(in) :: a, b
        r = 10*a + b
    end function

    function next(n) result(r)
        integer, intent(in) :: n
        class(t), allocatable :: r
        k = k + 1
        allocate(r)
        r%n = n + 1
    end function

    elemental subroutine add_component(a, b)
        class(t), intent(in) :: a
        type(t), intent(inout) :: b
        b%n = b%n + a%n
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
    integer :: m(3, 2), i, j(3)
    character(2) :: c(3) = ["ab", "cd", "ef"]
    type(t) :: y(3)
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
    ! Expressions of type character and derived type
    c = "ab"
    call prefix(achar(iachar(c(1)(1:1)) + 1), c)
    if (any(c /= "ba")) error stop 11
    y%n = [1, 2, 3]
    k = 0
    call add_component(next(y(1)%n), y)
    if (any(y%n /= [3, 4, 5]) .or. k /= 1) error stop 12
    call add_component((y(1)), y)
    if (any(y%n /= [6, 7, 8])) error stop 13
    ! The assignment changes the scalar argument of a pure function
    i = 1
    m = 1
    m(:, i) = scaled_sum((m(1, i)), m(:, i))
    if (any(m(:, 1) /= 11)) error stop 14
    m = 1
    m(:, i) = scaled_sum(m(1, i), m(:, i))
    if (any(m(:, 1) /= 11)) error stop 15
    x = [1, 2, 3, 4]
    x(1:3) = scaled_sum(x(1), x(2:4))
    if (any(x /= [12, 13, 14, 4])) error stop 16
    ! The subroutine changes the subscript
    x = [1, 2, 3, 4]
    j = [1, 2, 3]
    call add((x(j(1))), j)
    if (any(j /= [2, 3, 4])) error stop 17
    print *, "ok"
end program
