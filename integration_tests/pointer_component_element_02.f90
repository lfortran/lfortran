! An out-of-bounds element of an array component across an array of
! derived type, as a pointer target, stops with a bounds error.
program pointer_component_element_02
implicit none
type :: row
    integer :: id
    real :: cells(3)
end type
type(row), target :: table(4)
real, pointer :: mid(:)
integer :: k
table%id = 7
do k = 1, 4
    table(k)%cells = k
end do
k = 4
mid => table%cells(k)
print *, mid
end program
