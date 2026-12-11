module modules_104_m1
    implicit none
    public :: initialize, run, helper
contains
    subroutine initialize(x)
        integer, intent(inout) :: x
        x = x + 1
    end subroutine

    subroutine run(x)
        integer, intent(inout) :: x
        x = x + 2
    end subroutine

    integer function helper(x)
        integer, intent(in) :: x
        helper = x * 5
    end function
end module
