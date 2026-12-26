! An unallocated allocatable actual argument of an optional VALUE dummy argument is
! absent, also if other optional dummy arguments precede it
module value_attribute_13_mod
    implicit none
    type :: t
        integer, allocatable :: x
    end type
contains
    integer function f(a, b, c)
        integer, intent(in) :: a
        integer, intent(in), optional :: b
        integer, value, optional :: c
        f = a
        if (present(b)) f = f + 10
        if (present(c)) then
            f = f + 100*c
            c = 0
        end if
    end function

    subroutine s(a, b, n)
        real, value, optional :: a
        real, value, optional :: b
        integer, intent(out) :: n
        n = 0
        if (present(a)) n = n + 1
        if (present(b)) n = n + 2
    end subroutine
end module

program value_attribute_13
    use value_attribute_13_mod
    implicit none
    type(t) :: q
    real, allocatable :: r
    integer :: n
    if (f(1, 2, q%x) /= 11) error stop 1
    if (f(1, c=q%x) /= 1) error stop 2
    call s(b=r, n=n)
    if (n /= 0) error stop 3
    call s(1.0, r, n)
    if (n /= 1) error stop 4
    allocate(q%x, source=3)
    allocate(r, source=2.0)
    if (f(1, 2, q%x) /= 311) error stop 5
    if (f(1, c=q%x) /= 301) error stop 6
    if (q%x /= 3) error stop 7
    call s(b=r, n=n)
    if (n /= 2) error stop 8
    print *, "ok"
end program
