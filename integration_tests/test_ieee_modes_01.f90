program test_ieee_modes_01
    use, intrinsic :: ieee_arithmetic
    use, intrinsic :: ieee_exceptions
    implicit none

    type(ieee_modes_type) :: saved_default, saved_a, saved_b, saved_up, saved_dn
    type(ieee_round_type) :: rmode
    logical :: h, h_all(5)

    ! Save initial default modes
    call ieee_get_modes(saved_default)

    ! Clear flags and ensure halting is off initially
    call ieee_set_flag(ieee_all, .false.)
    call ieee_set_halting_mode(ieee_all, .false.)

    ! 1. Save rounding mode = ieee_down and halting mode (if supported)
    call ieee_set_rounding_mode(ieee_down)
    if (ieee_support_halting(ieee_invalid)) then
        call ieee_set_halting_mode(ieee_invalid, .true.)
    end if
    if (ieee_support_halting(ieee_overflow)) then
        call ieee_set_halting_mode(ieee_overflow, .false.)
    end if
    if (ieee_support_halting(ieee_divide_by_zero)) then
        call ieee_set_halting_mode(ieee_divide_by_zero, .true.)
    end if
    call ieee_get_modes(saved_a)

    ! Change both rounding mode and halting modes to different values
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
    call ieee_get_modes(modes=saved_b)

    ! Restore saved_a and verify rounding and halting modes
    call ieee_set_modes(saved_a)
    call ieee_get_rounding_mode(rmode)
    if (rmode /= ieee_down) error stop 1
    if (ieee_support_halting(ieee_invalid)) then
        call ieee_get_halting_mode(ieee_invalid, h)
        if (.not. h) error stop 2
    end if
    if (ieee_support_halting(ieee_overflow)) then
        call ieee_get_halting_mode(ieee_overflow, h)
        if (h) error stop 3
    end if
    if (ieee_support_halting(ieee_divide_by_zero)) then
        call ieee_get_halting_mode(ieee_divide_by_zero, h)
        if (.not. h) error stop 4
    end if

    ! Restore saved_b (with keyword argument) and verify
    call ieee_set_modes(modes=saved_b)
    call ieee_get_rounding_mode(rmode)
    if (rmode /= ieee_up) error stop 5
    if (ieee_support_halting(ieee_invalid)) then
        call ieee_get_halting_mode(ieee_invalid, h)
        if (h) error stop 6
    end if
    if (ieee_support_halting(ieee_overflow)) then
        call ieee_get_halting_mode(ieee_overflow, h)
        if (.not. h) error stop 7
    end if
    if (ieee_support_halting(ieee_divide_by_zero)) then
        call ieee_get_halting_mode(ieee_divide_by_zero, h)
        if (h) error stop 8
    end if

    ! 2. Verify rounding mode restored by ieee_set_modes affects FP arithmetic
    !    even under --fast in a subroutine that only calls ieee_set_modes
    call ieee_set_halting_mode(ieee_all, .false.)
    call ieee_set_flag(ieee_all, .false.)
    call ieee_set_rounding_mode(ieee_up)
    call ieee_get_modes(saved_up)
    call ieee_set_rounding_mode(ieee_down)
    call ieee_get_modes(saved_dn)
    call check_rounding_via_set_modes(saved_up, saved_dn, 1.0d0, 3.0d0)

    ! 3. Verify via ieee_arithmetic re-export
    call test_via_ieee_arithmetic()

    ! 4. Restore initial default modes and verify
    call ieee_set_modes(saved_default)
    call ieee_get_rounding_mode(rmode)
    if (rmode /= ieee_nearest) error stop 30
    call ieee_get_halting_mode(ieee_all, h_all)
    if (any(h_all)) error stop 31

    call ieee_set_flag(ieee_all, .false.)
    print *, "ok"

contains

    subroutine check_rounding_via_set_modes(m_up, m_dn, a, b)
        type(ieee_modes_type), intent(in) :: m_up, m_dn
        real(8), intent(in) :: a, b
        real(8) :: r_up, r_dn

        call ieee_set_modes(m_up)
        r_up = a / b

        call ieee_set_modes(m_dn)
        r_dn = a / b

        if (.not. (r_up > r_dn)) error stop 20
    end subroutine check_rounding_via_set_modes

    subroutine test_via_ieee_arithmetic()
        use, intrinsic :: ieee_arithmetic, only: ieee_modes_type, &
            ieee_get_modes, ieee_set_modes, ieee_round_type, &
            ieee_get_rounding_mode, ieee_set_rounding_mode, &
            ieee_down, ieee_nearest, operator(/=)
        type(ieee_modes_type) :: m
        type(ieee_round_type) :: r

        call ieee_set_rounding_mode(ieee_down)
        call ieee_get_modes(m)
        call ieee_set_rounding_mode(ieee_nearest)
        call ieee_set_modes(m)
        call ieee_get_rounding_mode(r)
        if (r /= ieee_down) error stop 25
    end subroutine test_via_ieee_arithmetic

end program test_ieee_modes_01
