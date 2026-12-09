module dead_code_removal_01_mod
    implicit none
    logical, parameter :: DEBUG = .false.
contains
    pure subroutine assert_mod(condition, message)
        logical, intent(in) :: condition
        character(len=*), intent(in) :: message
        if (DEBUG) then
            if (.not. condition) then
                error stop "***" // new_line("a") // "ASSERTION FAILED. " // message
            end if
        end if
    end subroutine assert_mod

    pure subroutine assert_and(condition, message)
        logical, intent(in) :: condition
        character(len=*), intent(in) :: message
        if (DEBUG .and. .not. condition) then
            error stop "AND FAILED: " // message
        end if
    end subroutine assert_and

    subroutine clear_alloc(a)
        integer, allocatable, intent(out) :: a(:)
    end subroutine clear_alloc
end module dead_code_removal_01_mod

program dead_code_removal_01
    use dead_code_removal_01_mod, only: DEBUG, assert_mod, assert_and, clear_alloc
    implicit none

    logical, parameter :: ACTIVE = .true.
    character(len=5) :: s
    logical :: cond
    integer :: counter
    integer, allocatable :: arr(:)

    s = "world"
    cond = .true.
    counter = 0

    ! Dead internal assertion with constant and runtime string concatenation
    call assert_local(.false., "debug mode")
    call assert_local(.false., "hello " // s)
    if (cond) call assert_local(.false., "guarded " // s)

    ! Dead module assertions
    call assert_mod(.false., "mod " // s)
    call assert_and(.false., "and " // s)
    if (cond) call assert_mod(.false., "guarded mod " // s)

    ! Inline dead branch with string concatenation
    if (DEBUG) then
        error stop "inline " // s
    end if

    ! Live compile-time true branch must still execute
    if (ACTIVE) then
        counter = counter + 1
    end if
    if (counter /= 1) error stop

    ! Empty subroutine called with side-effectful argument must still evaluate argument
    call noop_int(bump(counter))
    if (counter /= 2) error stop

    ! Guarded empty subroutine with side-effectful condition must still evaluate condition
    if (bump_cond(counter)) call noop_int(0)
    if (counter /= 3) error stop

    ! Empty subroutine with intent(out) allocatable must still deallocate actual argument
    allocate(arr(4))
    arr = 42
    call clear_alloc(arr)
    if (allocated(arr)) error stop

    print "(a)", "ok"

contains

    pure subroutine assert_local(condition, message)
        logical, intent(in) :: condition
        character(len=*), intent(in) :: message
        if (DEBUG) then
            if (.not. condition) then
                error stop "LOCAL FAILED: " // message
            end if
        end if
    end subroutine assert_local

    subroutine noop_int(x)
        integer, intent(in) :: x
        if (DEBUG) then
            if (x < 0) error stop "unreachable"
        end if
    end subroutine noop_int

    integer function bump(n)
        integer, intent(inout) :: n
        n = n + 1
        bump = n
    end function bump

    logical function bump_cond(n)
        integer, intent(inout) :: n
        n = n + 1
        bump_cond = .true.
    end function bump_cond

end program dead_code_removal_01
