program pointer_component_section_inherited_01
implicit none
type :: base
  integer :: id
  real :: w
end type
type, extends(base) :: child
  real :: extra
end type
type(child), target :: c(3)
real, pointer :: rp(:)
c%w = 1.0
c%extra = -1.0
rp => c(2:3)%w
print *, rp
end program
