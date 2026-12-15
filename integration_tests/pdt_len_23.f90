! Elemental procedures and len PDTs: an elemental subroutine with a t(*)
! dummy, and an elemental function whose result len is the inquiry x%n of its
! dummy (C15121), applied to arrays. The result is assigned to an array with a
! constant len and to a deferred-len allocatable array (10.2.1.3).
module pdt_len_23_m
    implicit none

    type :: vector(dim)
        integer, len :: dim = 1
        real :: value
        real :: other(dim)
    end type

contains

    integer function rt(i)
        integer, intent(in) :: i
        rt = i + command_argument_count()
    end function

    elemental subroutine bump(x, d)
        type(vector(*)), intent(inout) :: x
        real, intent(in) :: d
        x%value = x%value + d
        x%other = x%other + d
    end subroutine

    elemental function doubled(x) result(r)
        type(vector(*)), intent(in) :: x
        type(vector(x%dim)) :: r
        r%value = 2 * x%value
        r%other = 2 * x%other
    end function

    elemental integer function dim_of(x)
        type(vector(*)), intent(in) :: x
        dim_of = x%dim
    end function

    subroutine run(m)
        integer, intent(in) :: m
        type(vector(m)) :: a(3), b(3)
        type(vector(:)), allocatable :: c(:)
        integer :: i
        do i = 1, 3
            a(i)%value = i
            a(i)%other = 10 * i
        end do
        call bump(a, 1.0)
        if (abs(a(2)%value - 3.0) > 1e-6) error stop "run: bump value"
        if (any(abs(a(3)%other - 31.0) > 1e-6)) error stop "run: bump other"
        b = doubled(a)
        if (any(dim_of(b) /= m)) error stop "run: dim_of(b)"
        if (abs(b(1)%value - 4.0) > 1e-6) error stop "run: b(1)%value"
        if (any(abs(b(3)%other - 62.0) > 1e-6)) error stop "run: b(3)%other"
        c = doubled(b(2:3))
        if (size(c) /= 2) error stop "run: size(c)"
        if (c(2)%dim /= m) error stop "run: c%dim"
        if (size(c(1)%other) /= m) error stop "run: size(c(1)%other)"
        if (abs(c(2)%value - 16.0) > 1e-6) error stop "run: c(2)%value"
        if (any(abs(c(1)%other - 84.0) > 1e-6)) error stop "run: c(1)%other"
    end subroutine

end module

program pdt_len_23
    use pdt_len_23_m
    implicit none
    type(vector(3)) :: x(2), y(2)
    type(vector(:)), allocatable :: z(:)

    x(1)%value = 1
    x(1)%other = [1, 2, 3]
    x(2)%value = 2
    x(2)%other = [4, 5, 6]
    y = doubled(x)
    if (any(abs(y(2)%other - [8, 10, 12]) > 1e-6)) error stop "y(2)%other"
    if (abs(y(1)%value - 2.0) > 1e-6) error stop "y(1)%value"
    z = doubled(y)
    if (z(1)%dim /= 3) error stop "z%dim"
    if (any(abs(z(1)%other - [4, 8, 12]) > 1e-6)) error stop "z(1)%other"

    call run(rt(4))
    call run(rt(1))
    print *, "ok"
end program
