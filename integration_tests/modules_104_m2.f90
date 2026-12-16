module modules_104_m2
    use modules_104_m1, m1_init => initialize
    use modules_104_m1, m1_run => run
    implicit none
    public :: initialize, run, use_helper
contains
    subroutine initialize(x)
        integer, intent(inout) :: x
        call m1_init(x)
        x = x + 10
    end subroutine

    subroutine run(x)
        integer, intent(inout) :: x
        call m1_run(x)
        x = x + 20
    end subroutine

    integer function use_helper(x)
        integer, intent(in) :: x
        use_helper = helper(x)
    end function
end module
