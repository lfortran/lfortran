module component_array_rank2_ptr_02_m
implicit none
type :: cell
  integer :: lo
  integer :: hi
end type
contains
subroutine set_p(p, grid)
  integer, pointer, intent(out) :: p(:,:)
  type(cell), target, intent(in) :: grid(:,:)
  p => grid%hi
end subroutine
end module

program component_array_rank2_ptr_02
use component_array_rank2_ptr_02_m
implicit none
type(cell), target :: grid(2,3)
integer, pointer :: p(:,:)
grid%hi = 1
call set_p(p, grid)
print *, p(2,3)
end program
