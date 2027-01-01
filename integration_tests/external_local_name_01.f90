! A declaration in an inner scope hides the external procedure of the same
! name that the host declares: a component, a local variable, a dummy argument
! and an entity of a BLOCK named `ex` are not the function `ex`.
module external_local_name_01_m
implicit none
real, external :: ex
contains
subroutine local_scalar
integer :: ex
ex = 5
if (ex /= 5) error stop 1
end subroutine
subroutine dummy(ex)
integer, intent(inout) :: ex
ex = ex + 1
end subroutine
real function host_reference(x)
real, intent(in) :: x
host_reference = ex(x)
end function
end module

program external_local_name_01
use external_local_name_01_m, only: local_scalar, dummy, host_reference
implicit none
real, external :: ex
type :: t
    real :: ex
end type
type(t) :: v
integer :: i
v%ex = 3
if (v%ex /= 3) error stop 2
if (ex(1.) /= 2) error stop 3
if (host_reference(4.) /= 8) error stop 4
i = 1
call local_scalar
call dummy(i)
if (i /= 2) error stop 5
call local_array
call local_string
block
    integer :: ex
    ex = 4
    if (ex /= 4) error stop 6
end block
if (ex(2.) /= 4) error stop 7
print *, "ok"
contains
subroutine local_array
integer :: ex(3)
ex = [4, 5, 6]
if (ex(2) /= 5) error stop 8
end subroutine
subroutine local_string
character(3) :: ex
ex = "abc"
if (ex /= "abc") error stop 9
end subroutine
end program

real function ex(x)
implicit none
real, intent(in) :: x
ex = 2*x
end function
