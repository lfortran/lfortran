module pointer_component_section_module_01_mod
implicit none
type :: t
  integer :: a
end type
integer, pointer :: p(:)
end module

program pointer_component_section_module_01
use pointer_component_section_module_01_mod
implicit none
type(t), target :: x(4)
x%a = [1, 2, 3, 4]
p => x(2:3)%a
print *, sum(p)
end program
