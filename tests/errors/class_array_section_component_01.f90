module class_array_section_component_01_m
implicit none
type :: gauge
    integer :: tag
    real :: level
end type
contains
    subroutine check(gs)
        class(gauge), target :: gs(:)
        real, pointer :: lv(:)
        lv => gs(1:3:2)%level
        print *, lv
    end subroutine
end module
