! `(n)` is an expression, so its dummy argument gets the value of `n`. So is
! `((l ? n : m))`, unlike the conditional argument `(l ? n : m)`.
subroutine parenthesized_argument_01(n, a, l, m)
    implicit none
    interface
        subroutine show(x, y)
            integer :: x, y(3)
        end subroutine
    end interface
    integer :: n, a(3), m
    logical :: l
    call show((n), (a))
    call show(n, a)
    call show(((l ? n : m)), a)
    call show((l ? n : m), a)
end subroutine
