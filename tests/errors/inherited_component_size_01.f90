program inherited_component_size_01
implicit none
type :: base
    complex :: z = (1.0, 0.0)
end type
type, extends(base) :: child
    integer :: tag = 0
end type
type(child), target :: c(3)
complex, pointer :: zp(:)
zp => c%z
print *, zp
end program
