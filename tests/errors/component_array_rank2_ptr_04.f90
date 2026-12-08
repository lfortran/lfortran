program component_array_rank2_ptr_04
implicit none
type :: cell
  integer :: lo
  integer :: hi
end type
type(cell), target :: grid(2,3)
grid%lo = 1
call show()
contains
subroutine show()
  integer, pointer, save :: p(:,:)
  p => grid%lo
  print *, p(2,3)
end subroutine
end program
