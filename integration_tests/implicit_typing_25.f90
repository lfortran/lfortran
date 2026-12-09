! Undeclared dummy procedure called only via CALL under IMPLICIT NONE
! does not need a type declaration (F2018 8.7).
module implicit_typing_25_state
    implicit none
    integer :: calls = 0
end module

real function call_noarg_fn(p)
    implicit none
    call p()
    call_noarg_fn = 1.0
end function

real function call_arg_fn(p, x)
    implicit none
    real, intent(inout) :: x
    call p(x)
    call_arg_fn = x + 1.0
end function

subroutine call_arg_sub(p, x)
    implicit none
    real, intent(inout) :: x
    call p(x)
end subroutine

subroutine bump_calls()
    use implicit_typing_25_state, only: calls
    implicit none
    calls = calls + 1
end subroutine

subroutine double_val(x)
    implicit none
    real, intent(inout) :: x
    x = 2.0 * x
end subroutine

program implicit_typing_25
    use implicit_typing_25_state, only: calls
    implicit none
    real, external :: call_noarg_fn, call_arg_fn
    external :: bump_calls, double_val, call_arg_sub
    real :: x, r

    r = call_noarg_fn(bump_calls)
    if (calls /= 1) error stop
    if (abs(r - 1.0) > 1e-6) error stop

    x = 3.0
    r = call_arg_fn(double_val, x)
    if (abs(x - 6.0) > 1e-6) error stop
    if (abs(r - 7.0) > 1e-6) error stop

    call call_arg_sub(double_val, x)
    if (abs(x - 12.0) > 1e-6) error stop

    print *, calls, x, r
end program
