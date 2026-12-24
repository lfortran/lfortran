! Attribute statements that precede the type declaration of their entity
subroutine intent_before(x)
    implicit none
    intent(in) :: x
    integer :: x
    x = 10  ! {Error} intent(in)
end subroutine

subroutine value_intent_out(x)
    implicit none
    value :: x
    intent(out) :: x
    integer :: x  ! {Error} value conflicts with intent(out)
end subroutine

subroutine value_then_intent_out(x)
    implicit none
    integer :: x
    value :: x
    intent(out) :: x  ! {Error} value conflicts with intent(out)
end subroutine

subroutine value_of_local(x)
    implicit none
    integer :: x, y
    value :: y  ! {Error} not a dummy variable
    y = x
end subroutine

subroutine value_of_procedure(f)
    implicit none
    interface
        subroutine f()
        end subroutine
    end interface
    value :: f  ! {Error} not a dummy variable
    call f()
end subroutine

subroutine present_of_required(x, y)
    implicit none
    optional :: x
    integer :: x, y
    if (present(x)) print *, x
    if (present(y)) print *, y  ! {Error} not optional
end subroutine
