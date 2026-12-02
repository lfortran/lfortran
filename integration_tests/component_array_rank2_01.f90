module component_array_rank2_01_mod
implicit none
type :: cell
  integer :: lo
  integer :: hi
end type
contains
subroutine check_dummy(g)
  type(cell), intent(inout), target :: g(:,:)
  integer, pointer :: p(:,:)
  associate (h => g%hi)
    if (any(shape(h) /= [2, 3])) error stop 20
    h(1,1) = 100
  end associate
  p => g%lo
  if (any(shape(p) /= [2, 3])) error stop 21
  if (p(1,3) /= 13) error stop 22
  block
    p => g%hi
  end block
  if (p(1,1) /= 100) error stop 23
end subroutine
end module

program component_array_rank2_01
use component_array_rank2_01_mod
implicit none
type(cell), target :: grid(2,3)
type(cell), allocatable, target :: agrid(:,:)
integer, pointer :: p(:,:)
integer :: i, j
do j = 1, 3
  do i = 1, 2
    grid(i,j) = cell(10*i + j, -1)
  end do
end do
associate (lows => grid%lo)
  if (any(shape(lows) /= [2, 3])) error stop 1
  if (lows(2,3) /= 23) error stop 2
  if (any(lows(2,:) /= [21, 22, 23])) error stop 3
  lows(1,2) = 99
end associate
if (grid(1,2)%lo /= 99 .or. grid(1,2)%hi /= -1) error stop 4
grid(1,2)%lo = 12

p => grid%lo
if (any(shape(p) /= [2, 3])) error stop 5
if (p(2,3) /= 23 .or. p(1,2) /= 12) error stop 6

allocate(agrid(0:1, -1:1))
agrid = grid
p => agrid%hi
if (any(lbound(p) /= 1)) error stop 7
p(2,1) = 7
if (agrid(1,-1)%hi /= 7 .or. agrid(1,-1)%lo /= 21) error stop 8

call check_dummy(grid)
if (grid(1,1)%hi /= 100) error stop 9
block
  p => grid%lo
end block
if (p(2,3) /= 23) error stop 10
print *, "OK"
end program
