! A module variable of derived type with a constant initial value in the C
! backend.
module struct_constant_01_mod
implicit none
type :: point
    integer :: k
    real(8) :: x
    logical :: l
end type
type(point) :: g = point(3, 1.5d0, .true.)
end module

program struct_constant_01
use struct_constant_01_mod
implicit none
if (g%k /= 3 .or. abs(g%x - 1.5d0) > 1d-12 .or. .not. g%l) error stop
g%k = 4
if (g%k /= 4) error stop
end program
