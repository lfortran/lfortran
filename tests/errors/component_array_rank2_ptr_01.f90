module component_array_rank2_ptr_01_m
implicit none
type :: cell
  integer :: lo
  integer :: hi
end type
type(cell), target :: grid(2,3)
integer, pointer :: p(:,:)
contains
subroutine set_p()
  p => grid%lo
end subroutine
end module

program component_array_rank2_ptr_01
use component_array_rank2_ptr_01_m
implicit none
call set_p()
print *, p(2,3)
end program
