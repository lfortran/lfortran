! `(n)` is an expression, so its dummy argument gets the value of `n`
subroutine parenthesized_argument_01(n, a)
    implicit none
    interface
        subroutine show(x, y)
            integer :: x, y(3)
        end subroutine
    end interface
    integer :: n, a(3)
    call show((n), (a))
    call show(n, a)
end subroutine
