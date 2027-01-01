module cc_derived_type_binding_rollback
    implicit none
    type :: BeforeBinding
    contains
        procedure, nopass :: before_binding
        generic :: run_before => before_binding
    end type

    type, abstract :: FailedBinding
        type(FailedBinding) :: item
    contains
        private
        procedure, nopass :: harmless
        procedure(abandoned_interface), nopass, deferred :: abandoned_deferred
        generic, private :: abandoned_generic => harmless
    end type

    type :: BeforeBinding
    contains
        procedure, nopass :: harmless
        generic, private :: run_before => harmless
    end type

    type :: IndependentBinding
        integer :: value
    contains
        procedure, nopass :: independent_binding
        generic :: run => independent_binding
    end type
contains
    subroutine before_binding()
    end subroutine
    subroutine harmless()
    end subroutine
    subroutine independent_binding()
    end subroutine
end module

module cc_derived_type_binding_after
    use cc_derived_type_binding_rollback, only: BeforeBinding, IndependentBinding
    implicit none
contains
    subroutine check_independent()
        type(BeforeBinding) :: b
        type(IndependentBinding) :: ind
        call b%run_before()
        call ind%run()
        missing_after_binding_failure = 1
    end subroutine
end module
