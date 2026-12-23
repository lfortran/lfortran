! `%VAL(arg)` is an actual argument of a procedure with an implicit interface,
! or corresponds to a dummy argument with the VALUE attribute.
module percent_val_01_mod
    interface generic
        module procedure by_reference, by_value
    end interface
contains
    subroutine by_reference(i)
        integer :: i
        i = 1
    end subroutine

    subroutine by_value(x)
        real, value :: x
        print *, x
    end subroutine
end module

subroutine explicit_interface()
    use percent_val_01_mod
    call by_reference(%val(3))  ! {Error}
    call by_value(%val(3.0))  ! Ok, a warning
    call generic(%val(3.0))  ! {Error}, not every specific has a VALUE dummy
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

subroutine array_reference(a, x)
    integer :: a(3), n
    type :: t
        integer :: c(3)
    end type
    type(t) :: x
    external :: f
    n = a(%val(2))  ! {Error}
    a(%val(2)) = 1  ! {Error}
    a = a(%val(2)) + 1  ! {Error}
    n = size(a(%val(1)))  ! {Error}
    n = x%c(%val(1))  ! {Error}
    call f(a(%val(2)))  ! {Error}
    print *, a(%val(2))  ! {Error}
end subroutine

subroutine allocate_shape()
    integer, allocatable :: b(:)
    allocate(b(%val(3)))  ! {Error}
end subroutine

subroutine external_definition(p)
    integer(8) :: p
    call external_subroutine(%val(p), 1.0)  ! {Error}, the type of the second one
    call external_subroutine(%val(p))  ! {Error}, the number
end subroutine

subroutine external_subroutine(a, n)
    integer :: a(*), n
    print *, a(1:n)
end subroutine
