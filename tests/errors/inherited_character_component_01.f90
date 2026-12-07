program inherited_character_component_01
implicit none
type :: base
    character(len=3) :: label = "abc"
end type
type, extends(base) :: child
    integer :: tag = 0
end type
type(child), target :: c(3)
character(len=3), pointer :: cp(:)
cp => c%label
print *, cp
end program
