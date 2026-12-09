program entry_34
    implicit none
    integer :: k, r

    interface
        subroutine s_all(k)
            integer :: k
        end subroutine
        subroutine s_all_e(k)
            integer :: k
        end subroutine
        subroutine s_goto(k)
            integer :: k
        end subroutine
        subroutine s_goto_e(k)
            integer :: k
        end subroutine
        integer function f_imp(n)
            integer, intent(in) :: n
        end function
        integer function f_imp_e(n)
            integer, intent(in) :: n
        end function
    end interface

    call s_all(k)
    if (k /= 3) error stop 1
    call s_all_e(k)
    if (k /= 3) error stop 2

    call s_goto(k)
    if (k /= 2) error stop 3
    call s_goto_e(k)
    if (k /= 2) error stop 4

    r = f_imp(10)
    if (r /= 12) error stop 5
    r = f_imp_e(10)
    if (r /= 12) error stop 6

    print *, "ok"
end program

subroutine s_all(k)
    implicit integer (a-z)
    entry s_all_e(k)
    all = 7
    select case (all)
    case (7)
        k = all / 2
    case default
        k = -1
    end select
end subroutine

subroutine s_goto(k)
    implicit integer (a-z)
    entry s_goto_e(k)
    all = 2
    go to (10, 20), all
10  k = 1
    return
20  k = 2
end subroutine

integer function f_imp(n)
    implicit integer (a-h)
    integer, intent(in) :: n
    entry f_imp_e(n)
    a = 5
    b = a / 2
    f_imp = n + b
end function
