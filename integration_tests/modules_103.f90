module modules_103_m1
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
        helper = x * 3
    end function
end module

! Multiple non-ONLY USE statements renaming different entities from the same module
module modules_103_m2
    use modules_103_m1, m1_init => initialize
    use modules_103_m1, m1_run => run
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

! Bare USE followed by rename USE
module modules_103_m3
    use modules_103_m1
    use modules_103_m1, m1_init => initialize
    implicit none
    public :: initialize, call_run
contains
    subroutine initialize(x)
        integer, intent(inout) :: x
        call m1_init(x)
        x = x + 100
    end subroutine

    subroutine call_run(x)
        integer, intent(inout) :: x
        call run(x)
    end subroutine
end module

! ONLY rename USE followed by bare USE
module modules_103_m4
    use modules_103_m1, only: m1_run => run
    use modules_103_m1
    implicit none
    public :: run, call_init
contains
    subroutine run(x)
        integer, intent(inout) :: x
        call m1_run(x)
        x = x + 200
    end subroutine

    subroutine call_init(x)
        integer, intent(inout) :: x
        call initialize(x)
    end subroutine
end module

! Re-export chain + explicit ONLY combined with rename
module modules_103_reexport
    use modules_103_m1
end module

module modules_103_m5
    use modules_103_reexport, re_init => initialize
    use modules_103_reexport, re_run => run
    implicit none
    public :: initialize, run
contains
    subroutine initialize(x)
        integer, intent(inout) :: x
        call re_init(x)
        x = x + 300
    end subroutine

    subroutine run(x)
        integer, intent(inout) :: x
        call re_run(x)
        x = x + 400
    end subroutine
end module

! Explicit ONLY combined with non-ONLY rename keeps both names accessible
module modules_103_m6
    use modules_103_m1, only: helper
    use modules_103_m1, h => helper
    implicit none
    public :: both_helpers
contains
    integer function both_helpers(x)
        integer, intent(in) :: x
        both_helpers = helper(x) + h(x)
    end function
end module

program modules_103
    use modules_103_m2, only: m2_init => initialize, m2_run => run, use_helper
    use modules_103_m3, only: m3_init => initialize, call_run
    use modules_103_m4, only: m4_run => run, call_init
    use modules_103_m5, only: m5_init => initialize, m5_run => run
    use modules_103_m6, only: both_helpers
    implicit none
    integer :: x

    x = 0
    call m2_init(x)
    if (x /= 11) error stop
    call m2_run(x)
    if (x /= 33) error stop
    if (use_helper(4) /= 12) error stop

    x = 0
    call m3_init(x)
    if (x /= 101) error stop
    call call_run(x)
    if (x /= 103) error stop

    x = 0
    call m4_run(x)
    if (x /= 202) error stop
    call call_init(x)
    if (x /= 203) error stop

    x = 0
    call m5_init(x)
    if (x /= 301) error stop
    call m5_run(x)
    if (x /= 703) error stop
    if (both_helpers(5) /= 30) error stop

    print *, "ok"
end program
