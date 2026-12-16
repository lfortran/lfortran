! Parallel loops the device cannot run, because they may print, run on the
! host instead (--gpu-allow-cpu-fallback), on threads with --openmp. Scalars
! of an intrinsic and of a derived type that one iteration defines are read
! after the loop, directly and in a procedure the loop calls, whose own
! `do concurrent` runs in order in each iteration that calls it.
module gpu_liveout_21_m
implicit none
integer, parameter :: n = 2048
type :: pt
    integer :: k = 0
    real :: x = 0
end type

contains

pure subroutine setp(y, v)
type(pt), intent(inout) :: y
integer, intent(in) :: v
y%k = v
end subroutine

pure subroutine scan(m, a, b, pos, q)
integer, intent(in) :: m
real, intent(in) :: a(m)
real, intent(out) :: b(m)
integer, intent(out) :: pos
type(pt), intent(out) :: q
integer :: i
type(pt) :: y
y%k = -1
pos = -1
do concurrent (i = 1:m)
    b(i) = 4*a(i) + 1
    if (a(i) == 5000.0) then
        call setp(y, i)
        pos = i
    end if
end do
q = y
end subroutine

end module

program gpu_liveout_21
use gpu_liveout_21_m
implicit none
integer, parameter :: m = 8
real :: x(n), y(n), a(n, m), b(n, m)
integer :: i, j, found, posv(m)
type(pt) :: p, q, qv(m)
do i = 1, n
    x(i) = i
end do

found = -1
p%k = -1
p%x = -1
q = pt(-1, -1.0)
do concurrent (i = 1:n)
    if (x(i) < 0) print *, "negative", i
    y(i) = 2*x(i)
    if (i == 100) then
        found = i
        p%k = i
        p%x = x(i)
    end if
    if (i == 200) q = pt(i, 3*x(i))
end do
if (found /= 100) error stop 1
if (p%k /= 100 .or. p%x /= 100) error stop 2
if (q%k /= 200 .or. q%x /= 600) error stop 3
if (any(y /= 2*x)) error stop 4

do j = 1, m
    do i = 1, n
        a(i, j) = i + j
    end do
    a(100 + j, j) = 5000.0
end do
do concurrent (j = 1:m)
    if (a(1, j) < 0) print *, "negative", j
    call scan(n, a(:, j), b(:, j), posv(j), qv(j))
end do
do j = 1, m
    if (posv(j) /= 100 + j) error stop 5
    if (qv(j)%k /= 100 + j) error stop 6
    do i = 1, n
        if (b(i, j) /= 4*a(i, j) + 1) error stop 7
    end do
end do
print *, found, p%k, q%k, posv(1), qv(m)%k
print *, "ok"
end program
