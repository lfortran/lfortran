module shared_library_03_mod
    implicit none
    type :: t
        integer :: i = 7
        integer, allocatable :: v
    end type
contains
    subroutine set_value(x, val)
        class(t), intent(inout) :: x
        integer, intent(in) :: val
        x%i = val
        x%v = val
    end subroutine

    subroutine reset_value(x)
        class(t), intent(out) :: x
    end subroutine
end module
