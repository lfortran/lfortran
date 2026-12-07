module class_array_component_outlive_01_m
implicit none
type :: gauge
    integer :: tag
    real :: level
end type
real, pointer :: levels(:) => null()
contains
    subroutine set_levels(gs)
        class(gauge), target :: gs(:)
        levels => gs%level
    end subroutine
end module
