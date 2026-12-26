subroutine parenthesized_argument_01(n, a)
    integer(4), dimension(3) :: a
    integer(4) :: n
    interface
        subroutine show(x, y)
            integer(4) :: x
            integer(4), dimension(3) :: y
        end subroutine show

    end interface
    call show((n), (a))
    call show(n, a)
end subroutine parenthesized_argument_01

