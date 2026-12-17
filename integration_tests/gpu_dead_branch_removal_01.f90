module gpu_dead_branch_removal_01_m
implicit none
logical, parameter :: debug = .false.
contains
    pure integer function positive(x) result(r)
        integer, intent(in) :: x
        if (x <= 0) error stop 0
        r = x
    end function

    subroutine log_value(x)
        integer, intent(in) :: x
        if (debug) print *, "value", x
    end subroutine
end module

program gpu_dead_branch_removal_01
! A subroutine whose body is dead code is still called, with its actual
! argument evaluated, in a file with a loop the GPU runs: the argument
! references a pure function that executes ERROR STOP 0, the only way the
! program ends with status 0.
use gpu_dead_branch_removal_01_m
implicit none
integer, parameter :: n = 4096
integer :: a(n), i, k
do concurrent (i = 1:n)
    a(i) = 2*i
end do
if (sum(a) /= n*(n + 1)) error stop 1
k = -1
if (command_argument_count() > 5) k = 1
call log_value(positive(k))
error stop 2
end program
