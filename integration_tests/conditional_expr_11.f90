! Fortran 2023 conditional expressions whose arms hold an intrinsic array
! function: only the arm that is chosen is evaluated, also when the result is
! a scalar, and the test of a DO WHILE is evaluated before every iteration.
!
! This test is not labelled `gfortran`, for the same reason as
! conditional_expr_01 to 08 (see integration_tests/CMakeLists.txt).
module conditional_expr_11_m
implicit none
integer :: ncalls = 0
contains
function twice(xs) result(r)
    real, intent(in) :: xs(:)
    real :: r(size(xs))
    ncalls = ncalls + 1
    r = 2 * xs
end function

real function total(xs, keep)
    real, intent(in) :: xs(:)
    logical, intent(in), optional :: keep(:)
    total = (present(keep) ? sum(xs, mask=keep) : sum(xs))
end function

real function total_twice(xs, keep)
    real, intent(in) :: xs(:)
    logical, intent(in), optional :: keep(:)
    total_twice = (present(keep) ? sum(twice(xs), mask=keep) : sum(twice(xs)))
end function
end module

program conditional_expr_11
use conditional_expr_11_m
implicit none
real :: v(4), a(3), b(3)
logical :: c
integer :: n

v = [3.0, 9.0, 1.0, 5.0]
if (total(v) /= 18.0) error stop 1
if (total(v, [.true., .false., .true., .true.]) /= 9.0) error stop 2
if (total_twice(v) /= 36.0) error stop 3
if (ncalls /= 1) error stop 4
if (total_twice(v, [.true., .false., .true., .true.]) /= 18.0) error stop 5
if (ncalls /= 2) error stop 6

a = [8.0, 8.0, 8.0]
b = 0
c = .true.
n = 0
do while (any((c ? a : b) > 1.0))
    a = a / 2
    n = n + 1
end do
if (n /= 3) error stop 7

a = [8.0, 8.0, 8.0]
n = 0
do while ((c ? sum(a) : 0.0) > 3.0)
    a = a / 2
    n = n + 1
end do
if (n /= 3) error stop 8
print *, "OK"
end program
