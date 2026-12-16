module gpu_dead_branch_removal_02_m
implicit none
logical, parameter :: debug = .false.
contains
    pure logical function negative(x) result(r)
        integer, intent(in) :: x
        if (x <= 0) error stop 0
        r = .false.
    end function
end module

program gpu_dead_branch_removal_02
! An IF construct whose body is dead code still evaluates its condition, in
! a file with a loop the GPU runs: the condition references a pure function
! that executes ERROR STOP 0, the only way the program ends with status 0.
use gpu_dead_branch_removal_02_m
implicit none
integer, parameter :: n = 4096
integer :: a(n), i, k
do concurrent (i = 1:n)
    a(i) = 2*i
end do
if (sum(a) /= n*(n + 1)) error stop 1
k = -1
if (command_argument_count() > 5) k = 1
if (negative(k)) then
    if (debug) print *, "negative"
end if
error stop 2
end program
