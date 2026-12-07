module class_array_character_component_01_m
implicit none
type :: gauge
    integer :: tag
    character(len=3) :: label
end type
contains
    subroutine check(gs)
        class(gauge), target :: gs(:)
        associate (a => gs%label)
            print *, a
        end associate
    end subroutine
end module
