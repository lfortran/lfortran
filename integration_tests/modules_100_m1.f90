module modules_100_m1
    ! bind(c) procedures whose bodies call intrinsics that are compiled to
    ! helper procedures.
    implicit none
contains
    integer function count_nonblank(n) bind(c, name="modules_100_count_nonblank")
        integer, value :: n
        character(len=10) :: s
        s = "  hi  "
        count_nonblank = len_trim(adjustl(s)) + n
    end function

    subroutine copy_bits(from, to) bind(c)
        integer, intent(in) :: from
        integer, intent(inout) :: to
        call mvbits(from, 0, 4, to, 4)
    end subroutine
end module
