program pointer_inherited_component_01
    implicit none
    type :: plant_t
        character(5) :: label = "fern "
    end type
    type, extends(plant_t) :: tree_t
        integer :: rings = 0
    end type
    type(tree_t), target :: grove(3)
    character(5), pointer :: labels(:)
    labels => grove%label
    print *, labels
end program
