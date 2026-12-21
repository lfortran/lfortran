module gpu_dead_branch_removal_03_m
implicit none
integer :: calls = 0
contains
    function counted(n) result(r)
        integer, intent(in) :: n
        integer :: r(3)
        calls = calls + 1
        r = n
    end function
end module

program gpu_dead_branch_removal_03
! The condition of an IF statement and the selector of a SELECT CASE whose
! value is known at compile time still call the function they reference, in
! a file with a loop the GPU runs.
use gpu_dead_branch_removal_03_m
implicit none
integer, parameter :: n = 4096
integer :: a(n), i, k, taken
do concurrent (i = 1:n)
    a(i) = 2*i
end do
if (sum(a) /= n*(n + 1)) error stop 1
k = 1
taken = 0
if (size(counted(k)) == 3) taken = taken + 1
select case (size(counted(k + 1)))
case (3)
    taken = taken + 10
case default
    error stop 2
end select
if (taken /= 11) error stop 3
if (calls /= 2) error stop 4
print *, "ok"
end program
