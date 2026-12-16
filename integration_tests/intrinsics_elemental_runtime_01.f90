module intrinsics_elemental_runtime_01_mod
implicit none
integer :: ncalls
contains
    integer function next_value(v)
    integer, intent(in) :: v
    ncalls = ncalls + 1
    next_value = v
    end function
end module

program intrinsics_elemental_runtime_01
! Elemental intrinsics with arguments known only at run time (#16046)
use intrinsics_elemental_runtime_01_mod, only: ncalls, next_value
implicit none
real :: x, y, r
double precision :: d, e
integer :: i, j, k
integer(8) :: k8
complex :: c
logical :: l

x = 2.7
y = -1.5
d = 3.25d0
e = -2.0d0
i = 7
j = -3
c = (2.5, -1.0)
l = x > 1.0

! floor, ceiling, nint
if (floor(x) /= 2) error stop
if (floor(y) /= -2) error stop
if (floor(d) /= 3) error stop
k8 = floor(-d, kind=8)
if (k8 /= -4_8) error stop
if (ceiling(x) /= 3) error stop
if (ceiling(y) /= -1) error stop
if (ceiling(d) /= 4) error stop
if (nint(x) /= 3) error stop
if (nint(y) /= -2) error stop
if (nint(-x) /= -3) error stop
k8 = nint(d, kind=8)
if (k8 /= 3_8) error stop

! real, int
r = real(i)
if (abs(r - 7.0) > 1e-6) error stop
r = real(d)
if (abs(r - 3.25) > 1e-6) error stop
r = real(c)
if (abs(r - 2.5) > 1e-6) error stop
if (int(x) /= 2) error stop
if (int(y) /= -1) error stop
if (int(d) /= 3) error stop
if (int(c) /= 2) error stop
k8 = int(-d, kind=8)
if (k8 /= -3_8) error stop

! sqrt, log, log10, atan2
if (abs(sqrt(x) - 1.6431677) > 1e-6) error stop
if (abs(sqrt(d) - 1.8027756377319946d0) > 1d-14) error stop
if (abs(log(x) - 0.9932518) > 1e-6) error stop
if (abs(log10(x) - 0.4313638) > 1e-6) error stop
if (abs(atan2(x, y) - 2.0778949) > 1e-6) error stop
if (abs(atan2(d, e) - 2.1224513093234436d0) > 1d-14) error stop

! sign
if (abs(sign(x, y) - (-2.7)) > 1e-6) error stop
if (abs(sign(y, x) - 1.5) > 1e-6) error stop
if (abs(sign(d, e) - (-3.25d0)) > 1d-14) error stop
if (sign(i, j) /= -7) error stop
if (sign(j, i) /= 3) error stop
if (sign(j, j) /= -3) error stop
if (sign(i, i) /= 7) error stop

! mod, modulo
if (mod(i, j) /= 1) error stop
if (mod(-i, j) /= -1) error stop
if (mod(j, i) /= -3) error stop
if (modulo(i, j) /= -2) error stop
if (modulo(-i, -j) /= 2) error stop
if (modulo(j, i) /= 4) error stop
if (modulo(i, i) /= 0) error stop
k = 6
if (modulo(k, j) /= 0) error stop
if (abs(mod(x, y) - 1.2) > 1e-6) error stop
if (abs(mod(-x, -y) - (-1.2)) > 1e-6) error stop
if (abs(modulo(x, y) - (-0.3)) > 1e-6) error stop
if (abs(modulo(-x, -y) - 0.3) > 1e-6) error stop
if (abs(modulo(d, e) - (-0.75d0)) > 1d-14) error stop
if (abs(modulo(-d, -e) - 0.75d0) > 1d-14) error stop

! merge
if (merge(i, j, l) /= 7) error stop
if (merge(i, j, .not. l) /= -3) error stop
if (abs(merge(x, y, l) - 2.7) > 1e-6) error stop
if (abs(merge(d, e, x < y) - (-2.0d0)) > 1d-14) error stop

! each argument is evaluated once
ncalls = 0
if (modulo(next_value(-7), next_value(3)) /= 2) error stop
if (sign(next_value(-7), next_value(3)) /= 7) error stop
if (ncalls /= 4) error stop

print *, "ok"
end program
