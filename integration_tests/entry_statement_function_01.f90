! Statement functions defined after an ENTRY statement (#16059)

subroutine scale_values(x, y)
    implicit none
    real :: x, y, shift, twice, t
    entry scale_entry(x, y)
    twice(t) = 2.0*t
    shift(t) = twice(t) + 1.0
    y = shift(x)
end subroutine

subroutine only_entry()
    entry add_five(n)
    implicit integer (a-z)
    next(j) = j + 5
    n = next(n)
end subroutine

! Two entry points, one before and one after the statement functions
integer function steps(n)
    implicit none
    integer :: n, up, down, k, steps_up, steps_down
    up(k) = k + 10
    entry steps_up(n)
    down(k) = up(k) - 30
    steps = up(n)
    return
    entry steps_down(n)
    steps = down(n) + up(0)
end function

program entry_statement_function_01
    implicit none
    real :: y
    integer :: n
    integer, external :: steps, steps_up, steps_down
    call scale_values(1.0, y)
    if (abs(y - 3.0) > 1e-6) error stop 1
    call scale_entry(2.0, y)
    if (abs(y - 5.0) > 1e-6) error stop 2
    n = 3
    call add_five(n)
    if (n /= 8) error stop 3
    if (steps(1) /= 11) error stop 4
    if (steps_up(2) /= 12) error stop 5
    if (steps_down(3) /= -7) error stop 6
end program
