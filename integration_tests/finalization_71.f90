module finalization_71_mod
    implicit none

    integer :: log_len = 0
    character(len=16) :: log_entries(64)

    type :: t
        integer :: n = 0
    contains
        final :: t_final
    end type

    type, extends(t) :: t2
        integer :: m = 0
    contains
        final :: t2_final
    end type

contains

    subroutine reset_log()
        log_len = 0
        log_entries = ''
    end subroutine

    subroutine record(tag, val)
        character(len=*), intent(in) :: tag
        integer, intent(in) :: val
        character(len=16) :: buf
        write(buf, '(a,1x,i0)') trim(tag), val
        log_len = log_len + 1
        log_entries(log_len) = buf
    end subroutine

    subroutine t_final(x)
        type(t), intent(inout) :: x
        call record('final_t', x%n)
    end subroutine

    subroutine t2_final(x)
        type(t2), intent(inout) :: x
        call record('final_t2', x%m)
    end subroutine

    function make_class(n) result(s)
        integer, intent(in) :: n
        class(t), allocatable :: s
        allocate (s, source=t(n))
    end function

    function make_class_ext(n, m) result(s)
        integer, intent(in) :: n, m
        class(t), allocatable :: s
        allocate (s, source=t2(n, m))
    end function

    function make_alloc(n) result(s)
        integer, intent(in) :: n
        type(t), allocatable :: s
        allocate (s, source=t(n))
    end function

    function make_unalloc() result(s)
        class(t), allocatable :: s
    end function

    function make_val(n) result(s)
        integer, intent(in) :: n
        type(t) :: s
        s%n = n
    end function

    subroutine show_class(s)
        class(t), intent(in) :: s
        call record('show', s%n)
    end subroutine

    subroutine show_val(s)
        type(t), intent(in) :: s
        call record('show', s%n)
    end subroutine

    subroutine show_two(a, b)
        class(t), intent(in) :: a, b
        call record('show_two', a%n * 10 + b%n)
    end subroutine

    integer function get_n(s)
        class(t), intent(in) :: s
        call record('get_n', s%n)
        get_n = s%n
    end function

end module

program finalization_71
    use finalization_71_mod
    implicit none

    ! 1. class(t), allocatable function result passed to class(t), intent(in)
    call reset_log()
    call show_class(make_class(3))
    call record('end', 0)
    if (log_len /= 3) error stop 1
    if (trim(log_entries(1)) /= 'show 3') error stop 2
    if (trim(log_entries(2)) /= 'final_t 3') error stop 3
    if (trim(log_entries(3)) /= 'end 0') error stop 4

    ! 2. Extended dynamic type returned as class(t), allocatable
    call reset_log()
    call show_class(make_class_ext(4, 40))
    call record('end', 0)
    if (log_len /= 4) error stop 5
    if (trim(log_entries(1)) /= 'show 4') error stop 6
    if (trim(log_entries(2)) /= 'final_t2 40') error stop 7
    if (trim(log_entries(3)) /= 'final_t 4') error stop 8
    if (trim(log_entries(4)) /= 'end 0') error stop 9

    ! 3. type(t), allocatable function result passed to type(t), intent(in)
    call reset_log()
    call show_val(make_alloc(5))
    call record('end', 0)
    if (log_len /= 3) error stop 10
    if (trim(log_entries(1)) /= 'show 5') error stop 11
    if (trim(log_entries(2)) /= 'final_t 5') error stop 12
    if (trim(log_entries(3)) /= 'end 0') error stop 13

    ! 4. Non-allocatable type(t) function result passed to type(t), intent(in)
    call reset_log()
    call show_val(make_val(7))
    call record('end', 0)
    if (log_len /= 3) error stop 14
    if (trim(log_entries(1)) /= 'show 7') error stop 15
    if (trim(log_entries(2)) /= 'final_t 7') error stop 16
    if (trim(log_entries(3)) /= 'end 0') error stop 17

    ! 5. Multiple allocatable class(t) function results in one call
    call reset_log()
    call show_two(make_class(1), make_class(2))
    call record('end', 0)
    if (log_len /= 4) error stop 18
    if (trim(log_entries(1)) /= 'show_two 12') error stop 19
    if (trim(log_entries(4)) /= 'end 0') error stop 20
    if (.not. ((trim(log_entries(2)) == 'final_t 1' .and. trim(log_entries(3)) == 'final_t 2') .or. &
               (trim(log_entries(2)) == 'final_t 2' .and. trim(log_entries(3)) == 'final_t 1'))) error stop 21

    ! 6. Allocatable class(t) function result inside IF condition
    call reset_log()
    if (get_n(make_class(8)) == 8) then
        call record('body', 8)
    end if
    call record('after_if', 0)
    if (log_len /= 4) error stop 22
    if (trim(log_entries(1)) /= 'get_n 8') error stop 23
    if (trim(log_entries(2)) /= 'body 8') error stop 24
    if (trim(log_entries(3)) /= 'final_t 8') error stop 25
    if (trim(log_entries(4)) /= 'after_if 0') error stop 26

    ! 7. Unallocated allocatable function result assigned to allocated variable
    call test_unalloc_assign()

    ! 8. Structure constructor assignment does not finalize constructor temporary
    call test_ctor_assign()

    print *, 'ok'

contains

    subroutine test_unalloc_assign()
        class(t), allocatable :: x
        call reset_log()
        allocate (x, source=t(9))
        x = make_unalloc()
        call record('after_assign', 0)
        if (allocated(x)) error stop 27
        if (log_len /= 2) error stop 28
        if (trim(log_entries(1)) /= 'final_t 9') error stop 29
        if (trim(log_entries(2)) /= 'after_assign 0') error stop 30
    end subroutine

    subroutine test_ctor_assign()
        call reset_log()
        block
            type(t), allocatable :: a
            a = t(11)
            call record('in_block', a%n)
        end block
        call record('after_block', 0)
        if (log_len /= 3) error stop 31
        if (trim(log_entries(1)) /= 'in_block 11') error stop 32
        if (trim(log_entries(2)) /= 'final_t 11') error stop 33
        if (trim(log_entries(3)) /= 'after_block 0') error stop 34
    end subroutine

end program
