! Automatic local objects sized by type parameter inquiries on dummy
! arguments (8.3, 10.1.11): real :: w(x%n), character(len=x%n),
! type(t(n=x%n+1)), and a declaration list where a later entity uses an
! earlier entity's len (type(t(n=m)) :: a, b(a%n)). An INTENT(OUT) dummy's
! assumed len may be inquired in a specification expression (10.1.11 (9)).
module pdt_len_26_m
    implicit none

    type :: t(n)
        integer, len :: n
        integer :: v(n)
        character(len=n) :: s
    end type

contains

    integer function rt(i)
        integer, intent(in) :: i
        rt = i + command_argument_count()
    end function

    subroutine autos(x)
        type(t(*)), intent(in) :: x
        real :: w(x%n)
        character(len=x%n) :: c
        character(len=len(x%s) + 1) :: c1
        type(t(n=x%n + 1)) :: tmp
        type(t(2 * x%n)) :: tmp2(x%n)
        integer :: i
        if (size(w) /= x%n) error stop "autos: size(w)"
        if (len(c) /= x%n) error stop "autos: len(c)"
        if (len(c1) /= x%n + 1) error stop "autos: len(c1)"
        if (tmp%n /= x%n + 1) error stop "autos: tmp%n"
        if (size(tmp%v) /= x%n + 1) error stop "autos: size(tmp%v)"
        if (len(tmp%s) /= x%n + 1) error stop "autos: len(tmp%s)"
        if (size(tmp2) /= x%n) error stop "autos: size(tmp2)"
        if (tmp2(1)%n /= 2 * x%n) error stop "autos: tmp2%n"
        tmp%v(1:x%n) = x%v
        tmp%v(x%n + 1) = 0
        tmp%s = x%s // "!"
        if (sum(tmp%v) /= sum(x%v)) error stop "autos: tmp%v"
        if (tmp%s(x%n + 1:) /= "!") error stop "autos: tmp%s"
        do i = 1, x%n
            tmp2(i)%v = i
        end do
        if (sum(tmp2(x%n)%v) /= 2 * x%n * x%n) error stop "autos: tmp2%v"
    end subroutine

    subroutine chained(m)
        integer, intent(in) :: m
        type(t(n=m)) :: a, b(a%n)
        integer :: k(b(1)%n + a%n)
        if (a%n /= m) error stop "chained: a%n"
        if (size(b) /= m) error stop "chained: size(b)"
        if (b(m)%n /= m) error stop "chained: b%n"
        if (size(k) /= 2 * m) error stop "chained: size(k)"
    end subroutine

    subroutine out_inquiry(x)
        type(t(*)), intent(out) :: x
        integer :: w(x%n)
        w = 7
        x%v = w
        x%s = repeat("o", x%n)
    end subroutine

end module

program pdt_len_26
    use pdt_len_26_m
    implicit none
    type(t(4)) :: x4
    type(t(:)), allocatable :: xd

    x4%v = [1, 2, 3, 4]
    x4%s = "abcd"
    call autos(x4)
    allocate(t(rt(6)) :: xd)
    xd%v = 2
    xd%s = "uvwxyz"
    call autos(xd)
    call chained(rt(1))
    call chained(rt(5))
    call out_inquiry(x4)
    if (any(x4%v /= 7) .or. x4%s /= "oooo") error stop "out_inquiry(x4)"
    call out_inquiry(xd)
    if (size(xd%v) /= 6 .or. any(xd%v /= 7)) error stop "out_inquiry(xd)"
    print *, "ok"
end program
