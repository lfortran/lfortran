! ASR verification reports this error, after semantics. It cannot be tested in
! continue_compilation_1.f90, where the errors of semantics come first.
module final_generic_name_01
    implicit none
    type :: buffer
        integer :: n = 0
    contains
        final :: release
    end type
    interface release
        module procedure release
    end interface
contains
    subroutine release(b, code)
        type(buffer), intent(inout) :: b
        integer, intent(in) :: code
        b%n = code
    end subroutine
end module
