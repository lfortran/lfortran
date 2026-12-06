! A recursive function whose result len decreases with each level and that
! passes its own results on to the next level (15.6.2.1), and internal
! procedures that access a host's len PDT variable by host association
! (19.5.1.4), including a host automatic object with a run-time len.
module pdt_len_36_m
    implicit none

    type :: digits(n)
        integer, len :: n
        integer :: d(n)
    end type

contains

    integer function rt(i)
        integer, intent(in) :: i
        rt = i + command_argument_count()
    end function

    recursive function drop_first(x) result(r)
        type(digits(*)), intent(in) :: x
        type(digits(x%n - 1)) :: r
        r%d = x%d(2:)
    end function

    recursive integer function sum_down(x) result(s)
        type(digits(*)), intent(in) :: x
        if (x%n == 1) then
            s = x%d(1)
        else
            s = x%d(1) + sum_down(drop_first(x))
        end if
    end function

    recursive function prefix(x, k) result(r)
        type(digits(*)), intent(in) :: x
        integer, intent(in) :: k
        type(digits(k)) :: r
        if (k == 0) return
        associate (p => prefix(x, k - 1))
            r%d(1:k - 1) = p%d
        end associate
        r%d(k) = x%d(k)
    end function

    subroutine host(m)
        integer, intent(in) :: m
        type(digits(m)) :: h
        integer :: i
        h%d = [(i, i = 1, m)]
        call double_it()
        if (any(h%d /= [(2 * i, i = 1, m)])) error stop "host: double_it"
        if (host_len() /= m) error stop "host: host_len"
    contains
        subroutine double_it()
            h%d = 2 * h%d
        end subroutine
        integer function host_len()
            host_len = h%n + size(h%d) - m
        end function
    end subroutine

end module

program pdt_len_36
    use pdt_len_36_m
    implicit none
    type(digits(5)) :: x

    x%d = [1, 2, 3, 4, 5]
    if (sum_down(x) /= 15) error stop "sum_down"
    associate (y => drop_first(drop_first(x)))
        if (y%n /= 3 .or. any(y%d /= [3, 4, 5])) error stop "drop_first twice"
    end associate
    associate (p => prefix(x, rt(3)))
        if (p%n /= 3 .or. any(p%d /= [1, 2, 3])) error stop "prefix"
    end associate
    call host(rt(4))
    call host(rt(2))
    call internal()
    print *, "ok"
contains
    subroutine internal()
        x%d(5) = 50
        if (sum_down(x) /= 60) error stop "internal: host-associated x"
        if (x%n /= 5) error stop "internal: x%n"
    end subroutine
end program
