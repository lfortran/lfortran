program test_ieee_status_01
    use, intrinsic :: ieee_arithmetic
    use, intrinsic :: ieee_exceptions
    implicit none

    type(ieee_status_type) :: saved_default, saved_a, saved_b, saved_up, saved_dn
    type(ieee_round_type) :: rmode
    logical :: f, h, flags_all(5), halting_all(5)

    ! Ensure clean default state and save it
    call ieee_set_halting_mode(ieee_all, .false.)
    call ieee_set_flag(ieee_all, .false.)
    call ieee_set_rounding_mode(ieee_nearest)
    call ieee_get_status(saved_default)

    ! 1. Configure state A:
    !    rounding = ieee_down
    !    halting (if supported): invalid=T, overflow=F, divide_by_zero=T
    !    flags: invalid=F, overflow=T, divide_by_zero=F, underflow=T, inexact=F
    call ieee_set_rounding_mode(ieee_down)
    call ieee_set_halting_mode(ieee_all, .false.)
    if (ieee_support_halting(ieee_invalid)) then
        call ieee_set_halting_mode(ieee_invalid, .true.)
    end if
    if (ieee_support_halting(ieee_overflow)) then
        call ieee_set_halting_mode(ieee_overflow, .false.)
    end if
    if (ieee_support_halting(ieee_divide_by_zero)) then
        call ieee_set_halting_mode(ieee_divide_by_zero, .true.)
    end if
    call ieee_set_flag(ieee_all, .false.)
    call ieee_set_flag(ieee_overflow, .true.)
    call ieee_set_flag(ieee_underflow, .true.)
    call ieee_set_flag(ieee_inexact, .false.)
    call ieee_get_status(saved_a)

    ! 2. Configure state B:
    !    rounding = ieee_up
    !    halting (if supported): invalid=F, overflow=T, divide_by_zero=F
    !    flags: invalid=F, overflow=F, divide_by_zero=T, underflow=F, inexact=T
    call ieee_set_halting_mode(ieee_all, .false.)
    call ieee_set_flag(ieee_all, .false.)
    call ieee_set_rounding_mode(ieee_up)
    if (ieee_support_halting(ieee_invalid)) then
        call ieee_set_halting_mode(ieee_invalid, .false.)
    end if
    if (ieee_support_halting(ieee_overflow)) then
        call ieee_set_halting_mode(ieee_overflow, .true.)
    end if
    if (ieee_support_halting(ieee_divide_by_zero)) then
        call ieee_set_halting_mode(ieee_divide_by_zero, .false.)
    end if
    call ieee_set_flag(ieee_divide_by_zero, .true.)
    call ieee_set_flag(ieee_inexact, .true.)
    call ieee_get_status(status_value=saved_b)

    ! 3. Trap-safety check: enable halting on overflow and underflow (which are
    !    raised in saved_a), clear flags, then restore saved_a.
    !    Restoring raised flags must NOT trigger SIGFPE.
    call ieee_set_flag(ieee_all, .false.)
    if (ieee_support_halting(ieee_overflow)) then
        call ieee_set_halting_mode(ieee_overflow, .true.)
    end if
    if (ieee_support_halting(ieee_underflow)) then
        call ieee_set_halting_mode(ieee_underflow, .true.)
    end if

    call ieee_set_status(saved_a)

    call ieee_get_rounding_mode(rmode)
    if (rmode /= ieee_down) error stop 1
    call ieee_get_flag(ieee_invalid, f)
    if (f) error stop 2
    call ieee_get_flag(ieee_overflow, f)
    if (.not. f) error stop 3
    call ieee_get_flag(ieee_divide_by_zero, f)
    if (f) error stop 4
    call ieee_get_flag(ieee_underflow, f)
    if (.not. f) error stop 5
    call ieee_get_flag(ieee_inexact, f)
    if (f) error stop 6
    if (ieee_support_halting(ieee_invalid)) then
        call ieee_get_halting_mode(ieee_invalid, h)
        if (.not. h) error stop 7
    end if
    if (ieee_support_halting(ieee_overflow)) then
        call ieee_get_halting_mode(ieee_overflow, h)
        if (h) error stop 8
    end if
    if (ieee_support_halting(ieee_divide_by_zero)) then
        call ieee_get_halting_mode(ieee_divide_by_zero, h)
        if (.not. h) error stop 9
    end if

    ! 4. Restore saved_b (keyword argument) while divide_by_zero halting is
    !    enabled from saved_a and divide_by_zero flag is raised in saved_b.
    call ieee_set_status(status_value=saved_b)

    call ieee_get_rounding_mode(rmode)
    if (rmode /= ieee_up) error stop 10
    call ieee_get_flag(ieee_invalid, f)
    if (f) error stop 11
    call ieee_get_flag(ieee_overflow, f)
    if (f) error stop 12
    call ieee_get_flag(ieee_divide_by_zero, f)
    if (.not. f) error stop 13
    call ieee_get_flag(ieee_underflow, f)
    if (f) error stop 14
    call ieee_get_flag(ieee_inexact, f)
    if (.not. f) error stop 15
    if (ieee_support_halting(ieee_invalid)) then
        call ieee_get_halting_mode(ieee_invalid, h)
        if (h) error stop 16
    end if
    if (ieee_support_halting(ieee_overflow)) then
        call ieee_get_halting_mode(ieee_overflow, h)
        if (.not. h) error stop 17
    end if
    if (ieee_support_halting(ieee_divide_by_zero)) then
        call ieee_get_halting_mode(ieee_divide_by_zero, h)
        if (h) error stop 18
    end if

    ! 5. Verify rounding mode and flags via ieee_get_status/ieee_set_status
    !    under --fast optimization
    call ieee_set_halting_mode(ieee_all, .false.)
    call ieee_set_flag(ieee_all, .false.)
    call ieee_set_rounding_mode(ieee_up)
    call ieee_get_status(saved_up)
    call ieee_set_rounding_mode(ieee_down)
    call ieee_get_status(saved_dn)
    call check_rounding_via_set_status(saved_up, saved_dn, 1.0d0, 3.0d0)
    call check_flag_via_status(1.0d0, 3.0d0)

    ! 6. Verify via ieee_arithmetic re-export
    call test_via_ieee_arithmetic()

    ! 7. Restore initial default status and verify
    call ieee_set_status(saved_default)
    call ieee_get_rounding_mode(rmode)
    if (rmode /= ieee_nearest) error stop 30
    call ieee_get_flag(ieee_all, flags_all)
    if (any(flags_all)) error stop 31
    call ieee_get_halting_mode(ieee_all, halting_all)
    if (any(halting_all)) error stop 32

    print *, "ok"

contains

    subroutine check_rounding_via_set_status(s_up, s_dn, a, b)
        type(ieee_status_type), intent(in) :: s_up, s_dn
        real(8), intent(in) :: a, b
        real(8) :: r_up, r_dn

        call ieee_set_status(s_up)
        r_up = a / b

        call ieee_set_status(s_dn)
        r_dn = a / b

        if (.not. (r_up > r_dn)) error stop 20
    end subroutine check_rounding_via_set_status

    subroutine check_flag_via_status(a, b)
        real(8), intent(in) :: a, b
        type(ieee_status_type) :: st
        real(8) :: q
        logical :: flg

        call ieee_set_flag(ieee_inexact, .false.)
        q = a / b
        if (q == 0.0d0) error stop 21
        call ieee_get_status(st)

        call ieee_set_flag(ieee_inexact, .false.)
        call ieee_set_status(st)
        call ieee_get_flag(ieee_inexact, flg)
        if (.not. flg) error stop 22
    end subroutine check_flag_via_status

    subroutine test_via_ieee_arithmetic()
        use, intrinsic :: ieee_arithmetic, only: ieee_status_type, &
            ieee_get_status, ieee_set_status, ieee_round_type, &
            ieee_get_rounding_mode, ieee_set_rounding_mode, &
            ieee_down, ieee_nearest, operator(/=), &
            ieee_inexact, ieee_get_flag, ieee_set_flag
        type(ieee_status_type) :: st
        type(ieee_round_type) :: r
        logical :: flg

        call ieee_set_rounding_mode(ieee_down)
        call ieee_set_flag(ieee_inexact, .true.)
        call ieee_get_status(st)
        call ieee_set_rounding_mode(ieee_nearest)
        call ieee_set_flag(ieee_inexact, .false.)
        call ieee_set_status(st)
        call ieee_get_rounding_mode(r)
        call ieee_get_flag(ieee_inexact, flg)
        if (r /= ieee_down) error stop 25
        if (.not. flg) error stop 26
    end subroutine test_via_ieee_arithmetic

end program test_ieee_status_01
