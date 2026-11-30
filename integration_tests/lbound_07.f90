! The bounds of a named constant array are the declared ones, also for an
! implied-shape array such as a(2:*, 3:*), not those of its value.
program lbound_07
implicit none
integer, parameter :: a(2:*, 3:*) = reshape([1, 2, 3, 4], [2, 2])
integer, parameter :: b(0:2) = [5, 6, 7]
integer, parameter :: c(1, 2) = 0
integer, parameter :: d(11:*, 12:*) = c
integer :: y(2:3, 3:4), z(3)
if (any(lbound(a) /= [2, 3])) error stop
if (any(ubound(a) /= [3, 4])) error stop
if (any(lbound(b) /= [0])) error stop
if (any(ubound(b) /= [2])) error stop
if (any(lbound(d) /= [11, 12]) .or. any(ubound(d) /= [11, 13])) error stop
y = a
if (any(y /= reshape([1, 2, 3, 4], [2, 2]))) error stop
z = b + 1
if (any(z /= [6, 7, 8])) error stop
print *, "ok"
end program
