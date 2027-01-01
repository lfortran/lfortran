module derived_types_array_const_item_02_mod
    implicit none
    integer, parameter :: rk = 8
    type :: frame_t
        real(rk) :: axes(3, 3) = reshape([1, 0, 0, 0, 1, 0, 0, 0, 1], [3, 3])
    end type
    type(frame_t), parameter, public :: world_frame = frame_t()
contains
    subroutine is_identity(linear, ok)
        real(rk), intent(in) :: linear(3, 3)
        logical, intent(out) :: ok
        ok = all(linear == world_frame%axes)
    end subroutine
end module

program derived_types_array_const_item_02
    use derived_types_array_const_item_02_mod
    implicit none
    real(rk) :: a(3, 3)
    logical :: ok

    a = world_frame%axes
    if (.not. all(a == world_frame%axes)) error stop 1

    call is_identity(a, ok)
    if (.not. ok) error stop 2

    a(2, 3) = 5.0_rk
    if (all(a == world_frame%axes)) error stop 3

    call is_identity(a, ok)
    if (ok) error stop 4
end program
