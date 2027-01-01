! F2018 7.5.6.4: Main program and module variables are not finalized at
! program termination; only their storage is released, while local procedure
! variables of the same derived type still invoke user FINAL subroutines.
module finalization_teardown_01_m
    implicit none
    integer :: final_count = 0
    logical :: program_ended = .false.

    type :: inner_t
        integer, allocatable :: data(:)
    contains
        final :: fin_inner
    end type

    type :: outer_t
        type(inner_t), allocatable :: item
    contains
        final :: fin_outer
    end type

    type(outer_t) :: mod_var

contains
    subroutine fin_inner(x)
        type(inner_t), intent(inout) :: x
        if (program_ended) error stop 10
        final_count = final_count + 1
    end subroutine

    subroutine fin_outer(x)
        type(outer_t), intent(inout) :: x
        if (program_ended) error stop 20
        final_count = final_count + 10
    end subroutine

    subroutine test_local()
        type(outer_t) :: loc
        allocate(loc%item)
        allocate(loc%item%data(3))
        loc%item%data = [1, 2, 3]
    end subroutine
end module

program finalization_teardown_01
    use finalization_teardown_01_m
    implicit none
    type(outer_t) :: prog_var

    allocate(prog_var%item)
    allocate(prog_var%item%data(2))
    prog_var%item%data = [4, 5]

    allocate(mod_var%item)
    allocate(mod_var%item%data(2))
    mod_var%item%data = [6, 7]

    call test_local()
    if (final_count /= 11) error stop 1

    ! Any FINAL call during image teardown will trigger error stop 10/20.
    program_ended = .true.
end program
