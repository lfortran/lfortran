module implicit_interface_124_m
    implicit none

    type :: test_suite
        integer :: n = 0
    end type test_suite

    type :: runner
        integer :: total = 0
    contains
        procedure :: add_test
    end type runner

contains

    subroutine add_test(this, suite)
        class(runner), intent(inout) :: this
        class(test_suite), intent(in) :: suite
        this%total = this%total + suite%n
    end subroutine add_test

end module implicit_interface_124_m

! Defined in another file than its references
function make_suite() result(suite)
    use implicit_interface_124_m, only: test_suite
    implicit none
    type(test_suite) :: suite
    suite%n = 42
end function make_suite
