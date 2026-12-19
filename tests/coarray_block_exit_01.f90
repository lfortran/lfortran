! The coarrays of a BLOCK are deallocated before an EXIT that leaves it and
! targets an IF or SELECT CASE construct around it.
program coarray_block_exit_01
    implicit none
    print *, f_if(1) + f_select(1)

contains

    integer function f_if(mode) result(res)
        integer, intent(in) :: mode
        res = 0
        ifc: if (mode < 5) then
            blk: block
                integer, allocatable :: a(:)[:]
                allocate(a(10)[*])
                if (mode == 1) exit ifc
                res = 1
            end block blk
        end if ifc
    end function

    integer function f_select(mode) result(res)
        integer, intent(in) :: mode
        res = 0
        sel: select case (mode)
        case default
            blk: block
                integer, allocatable :: a(:)[:]
                allocate(a(10)[*])
                if (mode == 1) exit sel
                res = 1
            end block blk
        end select sel
    end function

end program
