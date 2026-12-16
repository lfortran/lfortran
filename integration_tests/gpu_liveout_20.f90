! A `do concurrent` in a procedure that a kernel calls runs in order, on
! the device and in the same procedure called from the host, with --openmp
! too: its scalars of a derived type, one defined by one iteration and read
! after the loop and one every iteration defines before it reads it, a work
! array and a scalar an ASSOCIATE names need no copy and no store back.
module gpu_liveout_20_m
implicit none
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

pure subroutine inner(n, a, b, pos)
integer, intent(in) :: n
real, intent(in) :: a(n)
real, intent(out) :: b(n)
integer, intent(out) :: pos
integer :: i
type(pt) :: y, w
real :: tmp(2), t
y%k = -1
do concurrent (i = 1:n)
    w%k = i
    w%x = a(i)
    tmp(1) = a(i)
    tmp(2) = 2*a(i)
    b(i) = 4*a(i) + 1 + (w%x - a(i)) + (tmp(2) - 2*tmp(1)) + (w%k - i)
    if (a(i) == 5000.0) call setp(y, i)
end do
pos = y%k
t = 0
associate (z => t)
    do concurrent (i = 1:n)
        z = a(i)
        b(i) = b(i) + (2*z - 2*a(i))
    end do
end associate
end subroutine

end module

program gpu_liveout_20
use gpu_liveout_20_m
implicit none
integer, parameter :: n = 2048, m = 8
real :: a(n, m), b(n, m), b1(n)
integer :: posv(m), i, j, p
do j = 1, m
    do i = 1, n
        a(i, j) = i + j
    end do
    a(100 + j, j) = 5000.0
end do
do concurrent (j = 1:m)
    call inner(n, a(:, j), b(:, j), posv(j))
end do
do j = 1, m
    if (posv(j) /= 100 + j) error stop 1
    do i = 1, n
        if (b(i, j) /= 4*a(i, j) + 1) error stop 2
    end do
end do
call inner(n, a(:, 3), b1, p)
if (p /= 103) error stop 3
do i = 1, n
    if (b1(i) /= 4*a(i, 3) + 1) error stop 4
end do
print *, posv(1), posv(m), p
print *, "ok"
end program
