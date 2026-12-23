! Names of intrinsic procedures in PUBLIC and PRIVATE statements of a module
! that references the procedures, but neither gives them the INTRINSIC
! attribute nor uses another module.
module access_stmt_02_mod
implicit none
private aint, huge, max, sqrt
public :: abs
real, parameter :: root = aint(sqrt(17.0))
integer, save :: largest = max(3, 5)
integer, save :: smallest = -huge(1)
real, parameter :: distance = abs(-2.5)
end module

program access_stmt_02
use access_stmt_02_mod
implicit none
if (abs(root - 4.0) > 1e-6) error stop
if (largest /= 5) error stop
! The intrinsic procedures are still accessible here.
if (abs(sqrt(9.0) - 3.0) > 1e-6) error stop
if (max(1, 2) /= 2) error stop
if (smallest + 1 /= -2147483646) error stop
if (abs(distance - 2.5) > 1e-6) error stop
if (huge(largest) /= 2147483647) error stop
print *, root, largest
end program
