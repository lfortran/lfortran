! A variable of an EQUIVALENCE set is not a pointer: an element of it can be
! passed to an array dummy argument, whichever variable is the storage.
module equivalence_57_mod
    implicit none
contains
    subroutine scale(x, n)
        integer, intent(in) :: n
        real, intent(inout) :: x(n)
        x = x * 10
    end subroutine

    subroutine set_first(k)
        integer, intent(inout) :: k(*)
        k(1) = 7
    end subroutine
end module

program equivalence_57
    use equivalence_57_mod
    implicit none
    real :: a(6), b(6), c(4), d(2, 2), e(5)
    integer :: i(6)
    equivalence (a(1), b(1)), (c, d), (e, i)
    a = [1.0, 2.0, 3.0, 4.0, 5.0, 6.0]
    call scale(a(3), 2)
    call scale(b(5), 2)
    if (any(a /= [1.0, 2.0, 30.0, 40.0, 50.0, 60.0])) error stop
    if (any(b /= a)) error stop
    c = [1.0, 2.0, 3.0, 4.0]
    call scale(c(2), 1)
    call scale(d(1, 2), 2)
    if (any(c /= [1.0, 20.0, 30.0, 40.0])) error stop
    e = 1.0
    i(6) = 0
    call scale(e(4), 2)
    call set_first(i(6))
    if (any(e /= [1.0, 1.0, 1.0, 10.0, 10.0]) .or. i(6) /= 7) error stop
end program
