! VALUE dummy arguments of a len PDT with an assumed len (C.2, 8.5.19): the
! dummy is an independent copy, so changes are not visible to the caller,
! while a non-VALUE dummy modifies the actual. Includes a character component
! and an automatic local array sized by the dummy's len.
module pdt_len_25_m
    implicit none

    type :: rec(n)
        integer, len :: n
        character(len=n) :: name
        real :: a(n)
        integer :: w(n + 1)
    end type

contains

    integer function rt(i)
        integer, intent(in) :: i
        rt = i + command_argument_count()
    end function

    integer function modify_copy(x)
        type(rec(*)), value :: x
        integer :: tmp(x%n)
        tmp = 5
        x%name = repeat("z", x%n)
        x%a = -1
        x%w = -2
        modify_copy = x%n + sum(x%w) + sum(tmp)
    end function

    subroutine modify_ref(x)
        type(rec(*)), intent(inout) :: x
        x%name = repeat("y", x%n)
        x%a = -3
        x%w = -4
    end subroutine

    subroutine run(n)
        integer, intent(in) :: n
        type(rec(n)) :: r
        r%name = repeat("a", n)
        r%a = 1
        r%w = 2
        if (modify_copy(r) /= n - 2 * (n + 1) + 5 * n) error stop "run: modify_copy result"
        if (r%name /= repeat("a", n)) error stop "run: name changed by VALUE"
        if (any(r%a /= 1)) error stop "run: a changed by VALUE"
        if (any(r%w /= 2)) error stop "run: w changed by VALUE"
        call modify_ref(r)
        if (r%name /= repeat("y", n)) error stop "run: name not changed"
        if (any(r%a /= -3)) error stop "run: a not changed"
        if (any(r%w /= -4)) error stop "run: w not changed"
    end subroutine

end module

program pdt_len_25
    use pdt_len_25_m
    implicit none
    call run(rt(3))
    call run(rt(6))
    print *, "ok"
end program
