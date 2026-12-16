module derived_types_269_m1
    implicit none
    type :: fill_t
        integer :: val
    end type
    type(fill_t), parameter :: sentinel = fill_t(42)
    interface assignment(=)
        module procedure assign_arr
    end interface
contains
    subroutine assign_arr(lhs, rhs)
        integer, intent(out) :: lhs(:)
        type(fill_t), intent(in) :: rhs
        lhs = rhs%val
    end subroutine
end module
