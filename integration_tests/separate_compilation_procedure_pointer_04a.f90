module separate_compilation_procedure_pointer_04a_mod
    implicit none
    private

    type, public :: tool_t
        procedure(), pointer, nopass :: run => default_action
    end type

contains

    subroutine default_action(value)
        integer, intent(out) :: value
        value = 42
    end subroutine

end module
