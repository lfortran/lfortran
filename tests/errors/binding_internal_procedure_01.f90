! A binding cannot name an internal procedure of the main program (#14918),
! also from a type declared in an internal procedure.
program binding_internal_procedure_01
    implicit none
    type :: t
        integer :: i = 0
    contains
        procedure :: set_a
    end type
    type(t) :: c
contains
    subroutine set_a(lhs, rhs)
        class(t), intent(inout) :: lhs
        integer, intent(in) :: rhs
        lhs%i = rhs
    end subroutine

    integer function get()
        get = 1
    end function

    subroutine h()
        type :: u
        contains
            procedure, nopass :: get
        end type
    end subroutine
end program
