program associate_definable_01
    implicit none
    type :: Box
        integer :: n
        integer :: unit
        logical :: opened
        character(32) :: buf
        integer, pointer :: p => null()
    end type
    integer, target :: t
    integer, pointer :: ptr
    type(Box), target :: b
    integer :: length

    t = 10
    b%n = 20
    b%opened = .false.
    b%buf = ""
    b%p => t

    ! TARGET attribute propagates to associate name of a TARGET selector.
    associate (a => t)
        ptr => a
        ptr = 11
    end associate
    if (t /= 11) error stop 1

    ! Modifiable associate names work in assignment and I/O definition contexts.
    open(newunit=b%unit, status="scratch")
    associate (an => b%n, aopened => b%opened, abuf => b%buf)
        inquire(iolength=an) 7
        if (an <= 0) error stop 2
        inquire(unit=b%unit, opened=aopened)
        if (.not. aopened) error stop 3
        write(abuf, "(i0)") 123
        read(abuf, *) an
        if (an /= 123) error stop 4
    end associate
    if (b%n /= 123 .or. .not. b%opened) error stop 5
    close(b%unit)

    ! INTENT(IN) pointer and pointer component targets remain definable through
    ! ASSOCIATE (F2018 9.2, 11.1.3.3).
    call modify_via_ptr_in(ptr, b)
    if (t /= 42) error stop 6

    ! Read-only associate names remain usable in non-defining I/O contexts.
    call inspect_readonly(b, length)
    if (length <= 0) error stop 7

    print *, "ok"
contains
    subroutine modify_via_ptr_in(p, bx)
        integer, pointer, intent(in) :: p
        type(Box), intent(in) :: bx
        associate (ap => p, abp => bx%p)
            ap = 30
            abp = 42
        end associate
    end subroutine

    subroutine inspect_readonly(bx, out_len)
        type(Box), intent(in) :: bx
        integer, intent(out) :: out_len
        character(32) :: tmp
        associate (an => bx%n, abuf => bx%buf)
            inquire(iolength=out_len) an
            write(tmp, "(i0)") an
            if (trim(tmp) /= "123") error stop 8
            if (trim(abuf) /= "123") error stop 9
        end associate
    end subroutine
end program
