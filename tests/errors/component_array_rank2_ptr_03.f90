program component_array_rank2_ptr_03
implicit none
type :: cell
  integer :: lo
  integer :: hi
end type
type :: view
  integer, pointer :: p(:,:) => null()
end type
type(cell), target :: grid(2,3)
type(view) :: v
grid%lo = 1
v%p => grid%lo
print *, v%p(2,3)
end program
