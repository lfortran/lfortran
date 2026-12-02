program pointer_component_element_inherited_01
implicit none
type :: base
  integer :: id
  real :: cells(3)
end type
type, extends(base) :: child
  real :: extra
end type
type(child), target :: c(3)
real, pointer :: mid(:)
integer :: k
do k = 1, 3
  c(k)%cells = [real(k), 10.0*k, 100.0*k]
end do
mid => c%cells(2)
print *, mid
end program
