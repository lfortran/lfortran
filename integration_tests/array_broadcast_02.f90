program array_broadcast_02
! The scalar operands of a whole-array expression are evaluated once,
! before any element of the target is assigned
implicit none
real :: a(3), b(3), c(3)
complex :: z(2), w(2)
integer(8) :: n(3), m(3)
integer :: iv(4)
integer :: ncalls, k

a(1) = 2.0
a(2) = 4.0
a(3) = 6.0
a = a / a(1)
if (abs(a(1) - 1.0) > 1e-6 .or. abs(a(2) - 2.0) > 1e-6) error stop 1
if (abs(a(3) - 3.0) > 1e-6) error stop 2

b(1) = 1.0
b(2) = 1.0
b(3) = 2.0
b = b / total(b)
if (abs(b(1) - 0.25) > 1e-6 .or. abs(b(3) - 0.5) > 1e-6) error stop 3

c(1) = 1.0
c(2) = 5.0
c(3) = 3.0
c = c(2) * c
if (c(1) /= 5.0 .or. c(2) /= 25.0 .or. c(3) /= 15.0) error stop 4

ncalls = 0
a = 1.0
b = a + next()
if (ncalls /= 1) error stop 5
if (b(1) /= 2.0 .or. b(3) /= 2.0) error stop 6
if (total(a*0.0 + next()) /= 6.0) error stop 7
if (ncalls /= 2) error stop 8

c = b
do k = 1, 3
    if (c(k) /= b(k)) error stop 9
end do

z = (1.0, 2.0)
w = z * (0.0, 1.0) + z(1)
if (w(1) /= (-1.0, 3.0) .or. w(2) /= (-1.0, 3.0)) error stop 10
z = z * z(1)
if (z(1) /= (-3.0, 4.0) .or. z(2) /= (-3.0, 4.0)) error stop 11

n = 3000000000_8
m = n + 1
if (m(3) /= 3000000001_8) error stop 12
n = 3
n = n + n(1)
if (n(1) /= 6 .or. n(2) /= 6 .or. n(3) /= 6) error stop 13

b = 2.0
ncalls = 0
do k = 1, 6
    select case (k)
    case (1)
        call check(b*2.0, 4.0)
    case (2)
        call check(b + next(), 3.0)
    case (4:4)
        call check(b - next(), 0.0)
    case default
        call check(-b, -2.0)
    end select
    if (k == 1 .and. ncalls /= 0) error stop 14
end do
if (ncalls /= 2) error stop 15

write(*,*) b + 1.0
write(*,*) "n:", n

a = 2.0
call wrapper(a)
call wrapper_n(3, a)

iv = 2
call check(iv + 1.0, 3.0)

a = 2.0
call add1(a)
if (a(1) /= 3.0 .or. a(2) /= 3.0 .or. a(3) /= 3.0) error stop 16

a = 2.0
b = 5.0
call test_mixed(a, b)
if (a(1) /= 6.0 .or. a(2) /= 6.0 .or. a(3) /= 6.0) error stop 17

c = 0.0
call fill_out(c, 7.0)
if (c(1) /= 7.0 .or. c(2) /= 7.0 .or. c(3) /= 7.0) error stop 18
call fill_out_explicit(c, 9.0)
if (c(1) /= 9.0 .or. c(2) /= 9.0 .or. c(3) /= 9.0) error stop 19

contains

subroutine wrapper(x)
real, intent(in) :: x(:)
call check(x + 1.0, 3.0)
end subroutine

subroutine wrapper_n(n, x)
integer, intent(in) :: n
real, intent(in) :: x(n)
call check(x + 1.0, 3.0)
end subroutine

subroutine add1(y)
real, intent(inout) :: y(3)
y = y + 1.0
call check(y + 1.0, 4.0)
end subroutine

subroutine test_mixed(x, y)
real, intent(inout) :: x(:)
real, intent(inout) :: y(3)
x = y + 1.0
end subroutine

subroutine fill_out(x, v)
real, intent(out) :: x(:)
real, intent(in) :: v
x = v
end subroutine

subroutine fill_out_explicit(x, v)
real, intent(out) :: x(3)
real, intent(in) :: v
x = v
end subroutine

subroutine check(x, v)
real, intent(in) :: x(:)
real, intent(in) :: v
integer :: i
do i = 1, size(x)
    if (x(i) /= v) error stop 20
end do
end subroutine

real function total(x) result(r)
real, intent(in) :: x(:)
integer :: i
r = 0
do i = 1, size(x)
    r = r + x(i)
end do
end function

real function next() result(r)
ncalls = ncalls + 1
r = ncalls
end function

end program
