! A parenthesized array such as (a), or +a or -a, is an expression, not a
! whole array, so its lower bounds are 1 and its upper bounds are its extents.
program lbound_09
implicit none
integer, parameter :: b(0:2) = [5, 6, 7]
integer, target :: ex(4:8)
integer, allocatable :: al(:, :)
integer, pointer :: q(:)
ex = 0
allocate(al(4:8, -1:0))
al = 1
q => ex
if (any(lbound((b)) /= [1]) .or. any(ubound((b)) /= [3])) error stop
if (any(lbound((ex)) /= [1]) .or. any(ubound((ex)) /= [5])) error stop
if (any(lbound((al)) /= [1, 1]) .or. any(ubound((al)) /= [5, 2])) error stop
if (lbound((q), 1) /= 1 .or. ubound((q), 1) /= 5) error stop
if (lbound(array=(ex), dim=1) /= 1 .or. ubound((al), 2) /= 2) error stop
if (lbound(ex, 1) /= 4 .or. ubound(al, 2) /= 0) error stop
if (any(lbound(+b) /= [1]) .or. any(ubound(+b) /= [3])) error stop
if (any(lbound((+b)) /= [1]) .or. lbound(-ex, 1) /= 1) error stop
if (any(ubound(2*al) /= [5, 2])) error stop
print *, "ok"
end program
