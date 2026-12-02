module pointer_component_element_dummy_01_mod
implicit none
type :: row
  integer :: id
  real :: cells(3)
end type
contains
subroutine middle(t, mid)
  type(row), target, intent(in) :: t(:)
  real, pointer, intent(out) :: mid(:)
  mid => t%cells(2)
end subroutine
end module

program pointer_component_element_dummy_01
use pointer_component_element_dummy_01_mod
implicit none
type(row), target :: table(4)
real, pointer :: mid(:)
table%id = 1
call middle(table, mid)
print *, size(mid)
end program
