! `%VAL(arg)` is an actual argument of a procedure with an implicit interface.
module percent_val_01_mod
contains
    subroutine by_reference(i)
        integer :: i
        i = 1
    end subroutine
end module

subroutine explicit_interface()
    use percent_val_01_mod
    call by_reference(%val(3))  ! {Error}
end subroutine

subroutine intrinsic_argument(i)
    integer :: i
    print *, abs(%val(i))  ! {Error}
end subroutine

subroutine array_argument(a)
    integer :: a(3)
    external :: f
    call f(%val(a))  ! {Error}
end subroutine

subroutine character_argument(c)
    character :: c
    call f(%val(c))  ! {Error}
end subroutine

subroutine complex_argument(z)
    complex :: z
    call f(%val(z))  ! {Error}
end subroutine
