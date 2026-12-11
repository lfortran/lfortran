module separate_compilation_85a
    implicit none

    type :: t_a
        integer :: val = 10
        integer, allocatable :: x(:)
    end type

contains

    subroutine reset_poly(a)
        class(t_a), intent(out) :: a
    end subroutine

    subroutine reset_static(a)
        type(t_a), intent(out) :: a
    end subroutine

end module
