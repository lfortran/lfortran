module finalization_70_mod
    implicit none

    integer :: single_count = 0
    integer :: scalar_count = 0
    integer :: arr_count = 0

    type :: t_single
        integer :: x = 0
    contains
        final destroy_single
    end type t_single

    type :: t_multi
        integer :: x = 0
    contains
        final destroy_scalar, destroy_arr
    end type t_multi

contains

    subroutine destroy_single(self)
        type(t_single), intent(inout) :: self
        single_count = single_count + self%x
    end subroutine destroy_single

    subroutine destroy_scalar(self)
        type(t_multi), intent(inout) :: self
        scalar_count = scalar_count + self%x
    end subroutine destroy_scalar

    subroutine destroy_arr(self)
        type(t_multi), intent(inout) :: self(:)
        integer :: i
        do i = 1, size(self)
            arr_count = arr_count + self(i)%x
        end do
    end subroutine destroy_arr

    subroutine run_single()
        type(t_single) :: s
        s%x = 7
    end subroutine run_single

    subroutine run_multi()
        type(t_multi) :: m
        type(t_multi) :: a(3)
        m%x = 11
        a(1)%x = 2
        a(2)%x = 3
        a(3)%x = 5
    end subroutine run_multi

end module finalization_70_mod

program finalization_70
    use finalization_70_mod
    implicit none

    call run_single()
    if (single_count /= 7) error stop

    call run_multi()
    if (scalar_count /= 11) error stop
    if (arr_count /= 10) error stop
end program finalization_70
