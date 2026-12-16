module dead_code_removal_03_m
implicit none
logical, parameter :: debug = .false.
contains
    pure recursive logical function is_even(x) result(r)
        integer, intent(in) :: x
        if (x < 0) error stop 0
        if (x == 0) then
            r = .true.
        else
            r = is_odd(x - 1)
        end if
    end function

    pure recursive logical function is_odd(x) result(r)
        integer, intent(in) :: x
        if (x == 0) then
            r = .false.
        else
            r = is_even(x - 1)
        end if
    end function
end module

program dead_code_removal_03
! An IF construct whose body does nothing still evaluates its condition
! when that references a pure function that can execute ERROR STOP, here
! through another pure function that references it in turn. The program
! ends with status 0 only through the ERROR STOP 0 the reference reaches.
use dead_code_removal_03_m
implicit none
integer, parameter :: n = 4096
integer :: a(n), i, k
do concurrent (i = 1:n)
    a(i) = 2*i
end do
if (sum(a) /= n*(n + 1)) error stop 1
k = -1
if (command_argument_count() > 5) k = 1
if (is_odd(k)) then
    if (debug) print *, "odd"
end if
error stop 2
end program
