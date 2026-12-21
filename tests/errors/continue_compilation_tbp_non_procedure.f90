module cc_tbp_non_procedure
    implicit none
    integer :: x

    type :: other
        integer :: a
    end type

    interface g
        module procedure s1
    end interface

    type :: t
    contains
        procedure :: f_var => x
        procedure :: f_type => other
        procedure :: f_gen => g
        procedure :: f_ok => s1
    end type

    type, abstract :: abs_t
    contains
        procedure(x), deferred :: f_def
    end type
contains
    subroutine s1(self)
        class(t), intent(in) :: self
    end subroutine
end module
