! A saved array coarray passed to array dummies that are not coarrays:
! assumed-shape, explicit-shape and assumed-size.
module coarrays_94_m
    implicit none
    integer :: m(4)[*]
contains
    integer function total(x)
        integer, intent(in) :: x(:)
        total = sum(x)
    end function

    subroutine scale(y, n, f)
        integer, intent(in) :: n, f
        integer, intent(inout) :: y(n)
        y = f * y
    end subroutine

    integer function first(z)
        integer, intent(in) :: z(*)
        first = z(1)
    end function
end module

program coarrays_94
    use coarrays_94_m
    implicit none
    integer :: a(10)[*], i
    a = [(i, i = 1, 10)]
    if (total(a) /= 55) error stop 1
    call scale(a, 10, this_image())
    if (any(a /= [(this_image() * i, i = 1, 10)])) error stop 2
    if (first(a) /= this_image()) error stop 3
    m = 7
    if (total(m) /= 28) error stop 4
    call scale(m, 4, 2)
    if (total(m) /= 56) error stop 5
    if (first(m) /= 14) error stop 6
    sync all
    if (a(10)[1] /= 10) error stop 7
    print *, "ok"
end program
