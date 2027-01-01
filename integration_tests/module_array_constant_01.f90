module module_array_constant_01_m
! A module array with constant values needs one copy of them in the program,
! as its initial value. Named constants are laid out where they are used.
implicit none
integer :: a(4) = [11, 12, 13, 14]
real :: r(3)
data r /1.5, 2*-2.5/
integer, protected :: p(2, 2) = reshape([1, 2, 3, 4], [2, 2])
integer, parameter :: k(3) = [21, 22, 23]
integer, parameter :: unused(3) = [31, 32, 33]
contains
subroutine change(j)
integer, intent(in) :: j
integer :: s(3) = [41, 42, 43]
s(j) = s(j) + 1
a(j) = a(j) + s(j)
end subroutine
integer function total(x)
integer, intent(in) :: x(:)
total = sum(x)
end function
end module

program module_array_constant_01
use module_array_constant_01_m
implicit none
integer :: j
if (any(a /= [11, 12, 13, 14])) error stop
if (any(r /= [1.5, -2.5, -2.5])) error stop
if (any(p(1, :) /= [1, 3]) .or. any(p(2, :) /= [2, 4])) error stop
do j = 1, 2
    call change(2)
end do
if (any(a /= [11, 12 + 43 + 44, 13, 14])) error stop
j = 2
if (k(j) /= 22) error stop
if (total(k) /= 66) error stop
end program
