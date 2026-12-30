! A COMMON statement may give the array specification of its object. A
! specification expression that follows may then reference an element of the
! array, or inquire about it.
module common_66_m
    implicit none
contains
    subroutine fill(k, a, b)
        integer, parameter :: m = 4
        integer, target :: rows
        integer :: cols, bounds
        common /dims/ rows(m), cols(m), bounds(0:1, 3:5)
        integer, intent(in) :: k
        integer, intent(out), dimension(rows(k), cols(k)) :: a
        integer, intent(out) :: b(size(rows) + rows(1), bounds(0, 4):bounds(1, 4))
        character(cols(1)) :: s
        integer :: work(ubound(bounds, 2))
        integer, pointer :: p(:)
        a = 7
        b = 8
        if (any(shape(a) /= [rows(k), cols(k)])) error stop 1
        if (size(b, 1) /= 5) error stop 2
        if (lbound(b, 2) /= -1 .or. ubound(b, 2) /= 2) error stop 3
        if (len(s) /= 5) error stop 4
        if (size(work) /= 5) error stop 5
        p => rows
        if (sum(p) /= 10) error stop 6
    end subroutine
end module

program common_66
    use common_66_m
    implicit none
    integer :: rows, cols, bounds
    common /dims/ rows(4), cols(4), bounds(0:1, 3:5)
    integer :: a(100), b(100)
    rows = [1, 2, 3, 4]
    cols = [5, 6, 7, 8]
    bounds = 0
    bounds(0, 4) = -1
    bounds(1, 4) = 2
    a = 0
    b = 0
    call fill(3, a, b)
    if (sum(a) /= 7 * 3 * 7) error stop 7
    if (sum(b) /= 8 * 5 * 4) error stop 8
    call inner(2, a)
    if (any(a(1:7) /= [1, 1, 1, 1, 1, 1, 7])) error stop 9
contains
    subroutine inner(k, x)
        integer, intent(in) :: k
        integer, intent(out) :: x(cols(k))
        x = 1
    end subroutine
end program
