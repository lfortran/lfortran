program array_bound_15
! lbound and ubound with a dim argument, including for the C++ backend
implicit none
integer :: a(3), b(-2:4, 0:5)
integer :: i, k, s
integer(8) :: u8
if (lbound(a, 1) /= 1) error stop
if (ubound(a, 1) /= 3) error stop
if (lbound(b, 1) /= -2) error stop
if (ubound(b, 1) /= 4) error stop
if (lbound(b, 2) /= 0) error stop
if (ubound(b, 2) /= 5) error stop
k = 2
if (lbound(b, k) /= 0) error stop
if (ubound(b, k) /= 5) error stop
k = 1
if (lbound(b, k + 1) /= 0) error stop
if (ubound(b, k) - lbound(b, k) + 1 /= 7) error stop
u8 = ubound(b, 1, kind=8)
if (u8 /= 4_8) error stop
s = 0
do i = lbound(a, 1), ubound(a, 1)
    a(i) = 10 * i
    s = s + a(i)
end do
if (s /= 60) error stop
call sub(3)
print *, lbound(a, 1), ubound(a, 1)
print *, lbound(b, 1), ubound(b, 1), lbound(b, 2), ubound(b, 2)
contains
subroutine sub(m)
integer, intent(in) :: m
integer :: d(m:m+2)
if (lbound(d, 1) /= 3) error stop
if (ubound(d, 1) /= 5) error stop
print *, lbound(d, 1), ubound(d, 1)
end subroutine
end program
