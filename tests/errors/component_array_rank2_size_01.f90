program component_array_rank2_size_01
implicit none
type :: node
  integer :: id
  complex :: z
end type
type(node), target :: nodes(2,2)
complex, pointer :: zs(:,:)
nodes%z = (1.0, 2.0)
zs => nodes%z
print *, zs(2,2)
end program
