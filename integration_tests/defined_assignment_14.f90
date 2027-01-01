! A defined assignment of an array to a scalar whose value is an array
! intrinsic: the value is an argument of the subroutine and is not stored in
! the scalar variable.
module defined_assignment_14_mod
implicit none
integer :: calls = 0
type :: total_t
    integer :: n = 0
    real :: total = 0
end type
interface assignment(=)
    module procedure int_from_array, real_from_int_matrix, total_from_array
end interface
contains
subroutine int_from_array(i, a)
    integer, intent(out) :: i
    integer, intent(in) :: a(:)
    calls = calls + 1
    i = 100*size(a) + a(1)
end subroutine
subroutine real_from_int_matrix(r, a)
    real, intent(out) :: r
    integer, intent(in) :: a(:, :)
    calls = calls + 1
    r = 10*size(a, 1) + size(a, 2) + a(2, 1)/8.0
end subroutine
subroutine total_from_array(t, a)
    type(total_t), intent(out) :: t
    real, intent(in) :: a(:)
    calls = calls + 1
    t%n = size(a)
    t%total = sum(a)
end subroutine
subroutine position(pulse, i)
    real, intent(in) :: pulse(:)
    integer, intent(out) :: i
    i = minloc(pulse)
end subroutine
integer function next(k)
    integer, intent(inout) :: k
    k = k + 1
    next = k
end function
end module

program defined_assignment_14
use defined_assignment_14_mod
implicit none
integer :: i, k, x(3, 2), j(2)
integer, allocatable :: y(:)
real :: r, p(4)
type(total_t) :: t, ts(2)

x = reshape([1, 2, 3, 4, 5, 6], [3, 2])
p = [3.0, 1.0, 2.0, 5.0]
allocate(y(3))
y = [5, 3, 9]
k = 2

call position(p, i)
if (i /= 102) error stop
i = minloc(y)
if (i /= 102) error stop
i = maxloc(x)
if (i /= 203) error stop
i = findloc(x, 5)
if (i /= 202) error stop
i = matmul(x, [1, 2])
if (i /= 309) error stop
i = sum(x, dim=1)
if (i /= 206) error stop
i = maxval(x, dim=2)
if (i /= 304) error stop
i = count(x > 1, dim=1)
if (i /= 202) error stop
i = cshift(x(:, 1), 1)
if (i /= 302) error stop
i = abs(-x(:, 2))
if (i /= 304) error stop
i = shape(x(1:k, :))
if (i /= 202) error stop
if (calls /= 11) error stop

! the value refers to the variable
i = 1
i = cshift(x(:, 1), i)
if (i /= 302) error stop

! the value is evaluated once
i = cshift(x(:, 1), next(k))
if (k /= 3) error stop
if (i /= 301) error stop

r = transpose(x)
if (abs(r - 23.5) > 1e-6) error stop
t = matmul(real(x), [1.0, 1.0])
if (t%n /= 3 .or. abs(t%total - 21) > 1e-5) error stop
ts(2) = sum(real(x), dim=1)
if (ts(2)%n /= 2 .or. abs(ts(2)%total - 21) > 1e-5) error stop
if (ts(1)%n /= 0) error stop

! the variable is an element of an array, in a loop and a one-line IF
j = 0
do k = 1, 2
    if (k == 2) j(k) = maxloc(x(:, k))
end do
if (any(j /= [0, 103])) error stop
print *, calls
if (calls /= 17) error stop
end program
