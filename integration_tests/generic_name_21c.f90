! The name `f` refers to the generic interface here. Where a procedure is
! needed, it is that of the specific procedure `f`.
module generic_name_21_procedures
    use generic_name_21_a
    use generic_name_21_b
    implicit none

    type :: bound
    contains
        procedure, nopass :: q => f
        procedure, nopass :: f
        procedure, nopass :: r => f_real
        generic :: any => q, r
    end type

    type, abstract :: base
    contains
        procedure(f), deferred, nopass :: q
    end type

    type, extends(base) :: extension
    contains
        procedure, nopass :: q => f
    end type

    type :: component
        procedure(f), pointer, nopass :: p => f
    end type

    interface g
        module procedure f
    end interface
    interface h
        procedure f, f_real
    end interface

    interface operator(.f.)
        procedure f
    end interface
end module

! The same with the generic interface only
module generic_name_21_generic_only
    use generic_name_21_b
    implicit none
    type :: bound_b
    contains
        procedure, nopass :: q => f
    end type
    interface k
        procedure f
    end interface
end module

! The procedure has another name where the generic interface is declared
module generic_name_21_other_name
    use generic_name_21_a, only: fa => f
    implicit none
    private
    public :: f
    interface f
        procedure fa, f_character
    end interface
contains
    integer function f_character(x)
        character(*), intent(in) :: x
        f_character = len(x)
    end function
end module
