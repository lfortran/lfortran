! A parenthesized array such as (a), or +a or -a, is an expression, not a
! whole array, so its lower bounds are 1 and its upper bounds are its extents,
! also for a dummy argument and in a constant expression.
program lbound_09
implicit none
integer, parameter :: b(0:2) = [5, 6, 7]
integer, target :: ex(4:8)
integer, allocatable :: al(:, :)
integer, pointer :: q(:)
integer, parameter :: n1 = ubound([1, 2, 3], 1), n2 = ubound((b), 1), n3 = sum(ubound(-b))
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
if (n1 /= 3 .or. n2 /= 3 .or. n3 /= 3) error stop
call check_dummy(ex, ex, 6)
print *, "ok"
contains
subroutine check_dummy(a, e, n)
integer, intent(in) :: n
integer, intent(in) :: a(3:), e(n:n+2)
if (any(lbound((a)) /= [1]) .or. lbound((a), 1) /= 1 .or. lbound(+e, 1) /= 1) error stop
if (lbound(a, 1) /= 3 .or. lbound(e, 1) /= 6) error stop
end subroutine
end program
