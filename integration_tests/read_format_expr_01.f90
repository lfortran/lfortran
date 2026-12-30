program read_format_expr_01
    implicit none
    type :: t
        character(len=10) :: fmt
    end type
    type(t) :: env
    character(len=10) :: fmt_str, body
    integer :: val, x, read

    env%fmt = "(I5)"
    fmt_str = "(I5)"
    body = "I5"
    val = 32
    x = 0
    read = 42
    if (read /= 42) error stop

    if (.false.) then
        read env%fmt
        read env%fmt, x
        read char(val)
        read get_fmt(1), x
        read fmt_str
        read fmt_str, x
        read "(" // trim(body) // ")"
        read "(" // trim(body) // ")", x
        read "(I5)"
        read "(I5)", x
        read 100
        read 100, x
    end if
100 format(I5)
    print *, "OK"
contains
    function get_fmt(n) result(res)
        integer, intent(in) :: n
        character(len=4) :: res
        if (n > 0) then
            res = "(I5)"
        else
            res = "(I4)"
        end if
    end function
end program
