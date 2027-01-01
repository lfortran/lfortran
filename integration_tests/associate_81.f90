module associate_81_mod
    ! An associate name is changed through a pointer to it that a procedure
    ! got from an INTENT(IN) dummy argument with the TARGET attribute.
    ! GFortran passes a temporary copy here and prints 0 0 0, but a pointer
    ! to such a dummy argument points to the actual argument (F2018 15.5.2.4).
    implicit none

    type :: t
        integer :: c(3) = 0
    end type

    integer, pointer :: gp(:) => null()

contains

    subroutine keep(v)
        integer, intent(in), target :: v(:)
        gp => v
    end subroutine

    function view(v) result(r)
        integer, intent(in), target :: v(:)
        integer, pointer :: r(:)
        r => v
    end function

end module

program associate_81
    use associate_81_mod
    implicit none
    type(t), target :: x(3)
    integer, pointer :: q(:)

    associate (w => x%c(2))
        call keep(w)
        gp = 5
    end associate
    print *, x%c(2)
    if (any(x%c(2) /= 5)) error stop 1

    associate (w => x%c(1))
        q => view(w)
        q = 6
    end associate
    print *, x%c(1)
    if (any(x%c(1) /= 6)) error stop 2

    associate (w => x%c(3))
        associate (z => view(w))
            z = 7
        end associate
    end associate
    print *, x%c(3)
    if (any(x%c(3) /= 7)) error stop 3
end program
