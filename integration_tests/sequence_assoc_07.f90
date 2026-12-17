module sequence_assoc_07_mod
implicit none
contains
subroutine fill_n(a, n)
integer, intent(in) :: n
real, intent(inout) :: a(n)
a = 3
end subroutine
end module

program sequence_assoc_07
! Standard sequence association (F2018 15.5.2.11) under --std=f23: an array
! element actual argument is associated with an assumed-size or
! explicit-shape dummy, which starts at that element (#20718).
use sequence_assoc_07_mod
implicit none
real :: x(3,3), z(4,2), w(3,3)
integer :: y(4)
character(len=3) :: c(4)
external :: fill_ext
x = 0
call sa(x(1,1))
if (any(x(:,1) /= 1)) error stop
call sa(x(1,2))
if (any(x(:,2) /= 1)) error stop
if (any(x(:,3) /= 0)) error stop
y = 0
call es(y(2))
if (any(y /= [0, 2, 2, 0])) error stop
z = 0
call fill_n(z(2,1), 5)
if (z(1,1) /= 0) error stop
if (any(z(2:4,1) /= 3)) error stop
if (any(z(1:2,2) /= 3)) error stop
if (any(z(3:4,2) /= 0)) error stop
w = 0
call fill_ext(w(1,3))
if (any(w(:,1:2) /= 0)) error stop
if (any(w(:,3) /= 4)) error stop
x(:,3) = [1, 2, 3]
if (abs(col_sum(x(1,3)) - 6) > 1e-6) error stop
c = 'aaa'
call cs(c(2))
if (any(c /= ['aaa', 'bbb', 'bbb', 'aaa'])) error stop
call any_type(y(3))
print *, "ok"
contains
subroutine sa(a)
real, intent(inout) :: a(3,*)
a(:,1) = 1
end subroutine
real function col_sum(a)
real, intent(in) :: a(3,*)
col_sum = sum(a(:,1))
end function
subroutine cs(a)
character(len=2), intent(inout) :: a(3)
a = 'bb'
end subroutine
subroutine any_type(a)
type(*), intent(in) :: a(*)
end subroutine
subroutine es(b)
integer, intent(inout) :: b(2)
b = 2
end subroutine
end program

subroutine fill_ext(a)
implicit none
real, intent(inout) :: a(*)
a(1:3) = 4
end subroutine
