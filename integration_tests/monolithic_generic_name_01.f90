program monolithic_generic_name_01
! The external procedures are members of a static library. The main program
! needs them only through generic interfaces of the same name.
use monolithic_generic_name_01_mod, only: double_it, power3 => cube
implicit none
integer :: i
real :: r
i = 21
call double_it(i)
if (i /= 42) error stop 1
r = 0.75
call double_it(r)
if (r /= 1.5) error stop 2
if (power3(-3) /= -27) error stop 3
print *, i, r, power3(2)
end program
