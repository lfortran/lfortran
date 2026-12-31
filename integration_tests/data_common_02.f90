! The initial values that a DATA statement of a procedure in another file
! gives to a COMMON block are there before the procedure is called, also
! through a different view, and calls do not give them again (#22145).
program data_common_02
implicit none
interface
    subroutine data_common_02_count(calls)
        integer, intent(out) :: calls
    end subroutine
    subroutine data_common_02_change()
    end subroutine
end interface
integer :: all_values(4), calls, other(2)
common /data_common_02_blk/ all_values
common /data_common_02_other/ other
if (any(all_values /= [10, 0, 4, 4])) error stop 1
if (any(other /= [0, 21])) error stop 2
call data_common_02_count(calls)
if (calls /= 11) error stop 3
call data_common_02_change()
call data_common_02_count(calls)
if (calls /= 112) error stop 4
if (any(all_values /= [112, 0, 6, 4])) error stop 5
if (any(other /= [2, 21])) error stop 6
end program
