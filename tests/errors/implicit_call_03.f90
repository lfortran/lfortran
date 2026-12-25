! With --implicit-arg-casting the actual arguments of an external procedure may
! have other types than the dummies, but not those of a module procedure, whose
! interface is explicit.
module implicit_call_03_mod
    implicit none
contains
    subroutine halves(v)
        integer(4), intent(inout) :: v(4)
        v = v + 1
    end subroutine
end module

program implicit_call_03
    use implicit_call_03_mod
    implicit none
    integer(8) :: w(2)
    w = 5
    call halves(w)
end program
