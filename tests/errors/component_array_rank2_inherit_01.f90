program component_array_rank2_inherit_01
implicit none
type :: cell
  integer :: lo
  integer :: hi
end type
type, extends(cell) :: big
  integer :: z
end type
type(big) :: g(2,3)
g%hi = 1
associate (h => g%hi)
  print *, h(2,3)
end associate
end program
