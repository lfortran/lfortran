! A pointer to a component of a CLASS array whose dynamic type size is not a
! multiple of the component size stops with a run-time error (not yet supported)
module class_array_component_03_m
implicit none
type :: base
    complex :: z
end type
type, extends(base) :: ext
    integer :: tag
end type
contains
    subroutine check(gs)
        class(base), target :: gs(:)
        complex, pointer :: zp(:)
        zp => gs%z
        print *, zp
    end subroutine
end module

program class_array_component_03
use class_array_component_03_m
implicit none
type(ext), target :: e(3)
e%z = [(1.0, 0.0), (2.0, 0.0), (3.0, 0.0)]
e%tag = 7
call check(e)
end program
