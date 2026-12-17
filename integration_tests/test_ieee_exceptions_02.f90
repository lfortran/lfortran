program test_ieee_exceptions_02
    use, intrinsic :: ieee_exceptions
    implicit none
    type(ieee_status_type) :: s
    type(ieee_flag_type) :: f(5), u(3)
    logical :: halting(3), flags(5)

    if (size(ieee_usual) /= 3) error stop 1
    if (size(ieee_all) /= 5) error stop 2

    u = ieee_usual
    f = ieee_all

    call ieee_get_status(s)
    call ieee_get_halting_mode(ieee_usual, halting)
    call ieee_set_halting_mode(ieee_usual, .false.)
    call ieee_set_halting_mode(ieee_usual, halting)

    call ieee_set_flag(ieee_all, .false.)
    call ieee_get_flag(ieee_all, flags)
    if (any(flags)) error stop 3

    call ieee_set_status(s)

    call test_only_import()
    call test_with_ieee_arithmetic()
    print *, "ok"

contains

    subroutine test_only_import()
        use, intrinsic :: ieee_exceptions, only: ieee_status_type, &
            ieee_get_status, ieee_set_status, ieee_usual, ieee_all
        type(ieee_status_type) :: st
        logical :: h(3)
        if (size(ieee_usual) /= 3) error stop 4
        if (size(ieee_all) /= 5) error stop 5
        call ieee_get_status(st)
        call ieee_set_status(st)
        h = .false.
        if (any(h)) error stop 6
    end subroutine

    subroutine test_with_ieee_arithmetic()
        use, intrinsic :: ieee_exceptions
        use, intrinsic :: ieee_arithmetic
        type(ieee_status_type) :: st
        type(ieee_flag_type) :: fa(5), fu(3)
        fa = ieee_all
        fu = ieee_usual
        call ieee_get_status(st)
        call ieee_set_status(st)
        if (size(fa) /= 5) error stop 7
        if (size(fu) /= 3) error stop 8
    end subroutine

end program
