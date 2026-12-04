! An absent optional character dummy of a bind(c) procedure that is passed
! on to an optional character dummy of a procedure that is not bind(c) is
! absent there too, also when it is a TARGET passed on to an intent(in)
! pointer dummy
module bindc_82_mod
    use iso_c_binding, only: c_char, c_bool
    implicit none
contains
    subroutine take_value(b, expect)
        character(kind=c_char, len=1), value, optional :: b
        logical, intent(in) :: expect
        if (present(b) .neqv. expect) error stop 1
        if (present(b)) then
            if (b /= 'q') error stop 2
        end if
    end subroutine

    subroutine take_in(b, expect)
        character(kind=c_char, len=1), intent(in), optional :: b
        logical, intent(in) :: expect
        if (present(b) .neqv. expect) error stop 3
        if (present(b)) then
            if (b /= 'q') error stop 4
        end if
    end subroutine

    subroutine take_assumed_length(b, expect)
        character(len=*), intent(in), optional :: b
        logical, intent(in) :: expect
        if (present(b) .neqv. expect) error stop 5
        if (present(b)) then
            if (len(b) /= 1) error stop 6
            if (b /= 'q') error stop 7
        end if
    end subroutine

    subroutine take_inout(b, expect)
        character(kind=c_char, len=1), intent(inout), optional :: b
        logical, intent(in) :: expect
        if (present(b) .neqv. expect) error stop 8
        if (present(b)) then
            if (b /= 'q') error stop 9
        end if
    end subroutine

    subroutine take_pointer(b, expect)
        character(kind=c_char, len=1), pointer, intent(in), optional :: b
        logical, intent(in) :: expect
        if (present(b) .neqv. expect) error stop 10
        if (present(b)) then
            if (.not. associated(b)) error stop 11
            if (b /= 'q') error stop 12
        end if
    end subroutine

    subroutine forward_target(expect, c) bind(c)
        logical(c_bool), value :: expect
        character(kind=c_char, len=1), optional, target :: c
        logical :: e
        e = expect
        call take_pointer(c, e)
    end subroutine

    subroutine forward(expect, c) bind(c)
        logical(c_bool), value :: expect
        character(kind=c_char, len=1), optional :: c
        logical :: e
        e = expect
        call take_value(c, e)
        call take_in(c, e)
        call take_assumed_length(c, e)
        call take_inout(c, e)
    end subroutine
end module

program bindc_82
    use bindc_82_mod
    implicit none
    character(kind=c_char, len=1), target :: c
    c = 'q'
    call forward(.true._c_bool, c)
    call forward(.false._c_bool)
    call forward_target(.true._c_bool, c)
    call forward_target(.false._c_bool)
    print *, "ok"
end program
