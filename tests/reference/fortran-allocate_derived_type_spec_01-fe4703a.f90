module allocate_derived_type_spec_01_m
implicit none
type :: base
    integer(4) :: x = 1
end type base
type, extends(base) :: ext
    integer(4) :: y = 2
end type ext
end module allocate_derived_type_spec_01_m

program allocate_derived_type_spec_01
use allocate_derived_type_spec_01_m, only: base
use allocate_derived_type_spec_01_m, only: ext
implicit none
type(base), allocatable :: b
allocate(ext :: b)
if (b%x /= 1) then
    error stop
end if
print "(I0)", b%x
end program allocate_derived_type_spec_01
