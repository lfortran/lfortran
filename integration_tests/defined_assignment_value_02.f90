! The defined assignments are in module procedures compiled from another
! file, whose module file stores the value and the call argument as copies.
program defined_assignment_value_02
use defined_assignment_value_02_m1
use defined_assignment_value_02_m2
implicit none
type(pt) :: row(3), b(4)
type(t) :: a(3)

call fill(row, 3)
if (any(row%x /= [11, 21, 31])) error stop 1

ncalls = 0
call fill_calls(row)
if (any(row%x /= [5, 6, 7])) error stop 2
if (ncalls /= 3) error stop 3

b%x = [1, 2, 3, 4]
call reverse(b)
if (any(b%x /= [5, 4, 3, 2])) error stop 4

call fill_ints(a)
if (any(a%i /= [8, 10, 12])) error stop 5

b%x = [1, 2, 3, 4]
call reverse_rank(b)
if (any(b%x /= [5, 4, 3, 2])) error stop 6

ncalls = 0
call fill_sum(a)
if (any(a%i /= 120)) error stop 7
if (ncalls /= 1) error stop 8

a = [t(1), t(2), t(3)]
if (any(a%i /= [2, 3, 4])) error stop 9
print *, row%x, b%x, a%i
end program defined_assignment_value_02
