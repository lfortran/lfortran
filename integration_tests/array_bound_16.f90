program array_bound_16
! lbound and ubound of a zero-extent dimension are 1 and 0
implicit none
integer :: c(4:2), e(3, 7:6)
integer :: k
if (lbound(c, 1) /= 1) error stop
if (ubound(c, 1) /= 0) error stop
k = 1
if (lbound(c, k) /= 1) error stop
if (ubound(c, k) /= 0) error stop
if (lbound(e, 1) /= 1) error stop
if (ubound(e, 1) /= 3) error stop
k = 2
if (lbound(e, k) /= 1) error stop
if (ubound(e, k) /= 0) error stop
call sub(0, 1)
call sub(7, 1)
print *, lbound(c, 1), ubound(c, 1), lbound(e, 2), ubound(e, 2)
contains
subroutine sub(m, k)
integer, intent(in) :: m, k
integer :: d(5:m)
if (m >= 5) then
    if (lbound(d, k) /= 5) error stop
    if (ubound(d, k) /= m) error stop
else
    if (lbound(d, k) /= 1) error stop
    if (ubound(d, k) /= 0) error stop
end if
print *, lbound(d, k), ubound(d, k)
end subroutine
end program
