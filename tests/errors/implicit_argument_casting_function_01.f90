! With --implicit-arg-casting the actuals of a reference to an external
! function may have other types than the dummies, but only their addresses are
! passed. A function that requires an explicit interface keeps the error.
integer function kshape(i, a)
    integer :: i, a(:)
    kshape = size(a) + i
end function

integer function kmaybe(i, a, n)
    integer :: i, a(4)
    integer, optional :: n
    kmaybe = merge(1, 0, present(n)) + a(1) + i
end function

integer function ktext(a, c)
    integer :: a(4)
    character(*) :: c
    ktext = len(c) + a(1)
end function

subroutine driver(work)
    real(8) :: work(*)
    print *, kshape(0, work(3))
    print *, kmaybe(0, work(3))
    print *, ktext(work(1), 7)
end subroutine

program implicit_argument_casting_function_01
    real(8) :: work(6) = 0
    call driver(work)
end program
