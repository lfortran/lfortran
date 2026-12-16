program array_broadcast_01
! Whole-array assignments, actual arguments and output items that
! broadcast a scalar to an array
implicit none
real :: a(3), b(3), c(3)
integer :: i(4), j(4), k
real(8) :: d(4)
real :: s

a = 1.0
do k = 1, 3
    if (a(k) /= 1.0) error stop
end do

b = a + 2.0
do k = 1, 3
    if (b(k) /= 3.0) error stop
end do

c = 2.0*b - a
do k = 1, 3
    if (c(k) /= 5.0) error stop
end do

c = -b
if (c(2) /= -3.0) error stop

i = 3
j = 2*i - 1
do k = 1, 4
    if (j(k) /= 5) error stop
end do

d = j
d = d/2
if (d(4) /= 2.5d0) error stop

call check(b + 1.0, 4.0)
call check_n(3, a*0.5, 0.5)
if (total(b*2.0) /= 18.0) error stop

call fill(c, 7.0)
if (c(1) /= 7.0 .or. c(3) /= 7.0) error stop

s = 0.0
do k = 1, 2
    s = s + 1.0
    if (k == 2) then
        call check(c - s, 5.0)
    end if
end do

print *, b + 1.0
print *, "j:", j

contains

subroutine check(x, v)
real, intent(in) :: x(:)
real, intent(in) :: v
integer :: m
do m = 1, size(x)
    if (x(m) /= v) error stop
end do
end subroutine

subroutine check_n(n, x, v)
integer, intent(in) :: n
real, intent(in) :: x(n)
real, intent(in) :: v
if (x(1) /= v .or. x(n) /= v) error stop
end subroutine

real function total(x) result(r)
real, intent(in) :: x(:)
integer :: m
r = 0
do m = 1, size(x)
    r = r + x(m)
end do
end function

subroutine fill(x, v)
real, intent(out) :: x(:)
real, intent(in) :: v
x = v
end subroutine

end program
