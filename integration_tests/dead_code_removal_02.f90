module dead_code_removal_02_m
implicit none
logical, parameter :: debug = .false.
interface checked
    module procedure checked_int
end interface
contains
    pure integer function positive(x) result(r)
        integer, intent(in) :: x
        if (x <= 0) error stop 0
        r = x
    end function

    pure integer function checked_int(x) result(r)
        integer, intent(in) :: x
        r = positive(x) + 1
    end function

    subroutine log_value(x)
        integer, intent(in) :: x
        if (debug) print *, "value", x
    end subroutine
end module

program dead_code_removal_02
! A subroutine that does nothing is still called with its actual argument
! evaluated when that references a pure function that can execute ERROR
! STOP, here through a generic name and another pure function. The program
! ends with status 0 only through the ERROR STOP 0 the reference reaches.
use dead_code_removal_02_m
implicit none
integer, parameter :: n = 4096
integer :: a(n), i, k
do concurrent (i = 1:n)
    a(i) = 2*i
end do
if (sum(a) /= n*(n + 1)) error stop 1
k = -1
if (command_argument_count() > 5) k = 1
call log_value(checked(k))
error stop 2
end program
