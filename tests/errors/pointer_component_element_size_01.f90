program pointer_component_element_size_01
implicit none
type :: kid
  integer :: age
  real :: height
end type
type :: family
  integer :: id
  type(kid) :: kids(3)
end type
type(family), target :: families(2)
type(kid), pointer :: second(:)
families(1)%kids = kid(1, 1.0)
families(2)%kids = kid(2, 2.0)
second => families%kids(2)
print *, second(2)%age
end program
