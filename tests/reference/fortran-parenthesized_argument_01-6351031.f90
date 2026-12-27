subroutine parenthesized_argument_01(n, a, l, m)
    integer(4), dimension(3) :: a
    logical(4) :: l
    integer(4) :: m
    integer(4) :: n
    interface
        subroutine show(x, y)
            integer(4) :: x
            integer(4), dimension(3) :: y
        end subroutine show

    end interface
    call show((n), (a))
    call show(n, a)
    if (l) then
        call show((n), a)
    else
        call show((m), a)
    end if
    if (l) then
        call show(n, a)
    else
        call show(m, a)
    end if
end subroutine parenthesized_argument_01

