! An internal procedure uses an assumed-length, assumed-shape character array
! of its host.
module nested_vars_36_mod
implicit none
contains
subroutine s(c, a)
character(len=*) :: c(:)
character(len=:), pointer :: a(:)
call inner()
if (len(a) /= 2) error stop
if (size(a) /= 3) error stop
contains
subroutine inner()
print *, c(1), c(2)
if (c(2) /= "def") error stop
if (len(c) /= 3) error stop
if (size(c) /= 2) error stop
if (a(3) /= "xy") error stop
end subroutine
end subroutine
end module

program nested_vars_36
use nested_vars_36_mod
implicit none
character(len=3) :: c(2)
character(len=2), target :: d(3)
character(len=:), pointer :: p(:)
c = ["abc", "def"]
d = "xy"
p => d
call s(c, p)
end program
