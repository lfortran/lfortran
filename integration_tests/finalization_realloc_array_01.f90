! F2018 7.5.6.2 / 7.5.6.3: Reallocation of an allocatable array of a
! non-polymorphic finalizable derived type on whole-array assignment invokes
! the rank-matching array FINAL subroutines in child-before-parent order,
! and derived-type assignment with an allocatable array component invokes
! them once per finalized old array value.
module finalization_realloc_array_01_m
    implicit none
    integer :: log_idx = 0
    character(len=32) :: events(20)

    type :: base_t
        integer :: id = 0
    contains
        final :: fin_base_1d
    end type

    type, extends(base_t) :: child_t
        integer, allocatable :: vals(:)
    contains
        final :: fin_child_1d
    end type

    type :: holder_t
        type(child_t), allocatable :: items(:)
    end type

contains
    subroutine record(msg)
        character(len=*), intent(in) :: msg
        log_idx = log_idx + 1
        events(log_idx) = msg
    end subroutine

    subroutine fin_base_1d(x)
        type(base_t), intent(inout) :: x(:)
        character(len=32) :: buf
        write(buf, '(A,I0)') 'base_1d:', size(x)
        call record(trim(buf))
    end subroutine

    subroutine fin_child_1d(x)
        type(child_t), intent(inout) :: x(:)
        character(len=32) :: buf
        write(buf, '(A,I0)') 'child_1d:', size(x)
        call record(trim(buf))
    end subroutine

    subroutine test_realloc()
        type(child_t), allocatable :: a(:)
        allocate(a(2))
        a(1)%id = 1; a(1)%vals = [10, 20]
        a(2)%id = 2; a(2)%vals = [30, 40]

        ! Reallocation on whole-array assignment with a different shape.
        a = [child_t(3, [50]), child_t(4, [60]), child_t(5, [70])]
        if (log_idx /= 2) error stop 1
        if (trim(events(1)) /= 'child_1d:2') error stop 2
        if (trim(events(2)) /= 'base_1d:2') error stop 3
    end subroutine

    subroutine test_holder_assign()
        type(holder_t) :: h1, h2
        allocate(h1%items(2))
        h1%items(1)%id = 1; h1%items(1)%vals = [1]
        h1%items(2)%id = 2; h1%items(2)%vals = [2]
        allocate(h2%items(1))
        h2%items(1)%id = 9; h2%items(1)%vals = [9]

        ! Intrinsic derived-type assignment replaces h1%items (size 2 -> 1).
        h1 = h2
        if (size(h1%items) /= 1) error stop 10
        if (h1%items(1)%id /= 9) error stop 11
    end subroutine
end module

program finalization_realloc_array_01
    use finalization_realloc_array_01_m
    implicit none

    call test_realloc()
    if (log_idx /= 4) error stop 4
    if (trim(events(3)) /= 'child_1d:3') error stop 5
    if (trim(events(4)) /= 'base_1d:3') error stop 6

    log_idx = 0
    call test_holder_assign()
    ! On h1 = h2: old h1%items(2) finalized -> child_1d:2, base_1d:2
    ! On exit of test_holder_assign: h1%items(1) and h2%items(1) finalized
    if (log_idx /= 6) error stop 12
    if (trim(events(1)) /= 'child_1d:2') error stop 13
    if (trim(events(2)) /= 'base_1d:2') error stop 14
    if (trim(events(3)) /= 'child_1d:1') error stop 15
    if (trim(events(4)) /= 'base_1d:1') error stop 16
    if (trim(events(5)) /= 'child_1d:1') error stop 17
    if (trim(events(6)) /= 'base_1d:1') error stop 18
end program
