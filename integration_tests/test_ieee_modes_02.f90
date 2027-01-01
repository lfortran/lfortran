program test_ieee_modes_02
    ! Verify that ieee_set_modes restores floating-point modes (rounding and
    ! halting) without altering exception flags (Fortran 2018 17.11.27).
    ! Kept separate from test_ieee_modes_01 (without gfortran label) because
    ! GFortran 15 clears raised exception flags in ieee_set_modes.
    use, intrinsic :: ieee_arithmetic
    use, intrinsic :: ieee_exceptions
    implicit none

    type(ieee_modes_type) :: saved_default, saved_a
    type(ieee_round_type) :: rmode
    logical :: h, f_div, f_inex, f_ovf, f_inv

    call ieee_get_modes(saved_default)
    call ieee_set_halting_mode(ieee_all, .false.)
    call ieee_set_flag(ieee_all, .false.)

    ! Raise ieee_overflow before saving modes
    call ieee_set_flag(ieee_overflow, .true.)
    call ieee_set_rounding_mode(ieee_to_zero)
    if (ieee_support_halting(ieee_invalid)) then
        call ieee_set_halting_mode(ieee_invalid, .true.)
    end if
    call ieee_get_modes(saved_a)

    ! Clear ieee_overflow and raise ieee_divide_by_zero + ieee_inexact
    call ieee_set_flag(ieee_overflow, .false.)
    call ieee_set_flag(ieee_divide_by_zero, .true.)
    call ieee_set_flag(ieee_inexact, .true.)
    call ieee_set_rounding_mode(ieee_nearest)
    if (ieee_support_halting(ieee_invalid)) then
        call ieee_set_halting_mode(ieee_invalid, .false.)
    end if

    ! Restoring modes must restore ieee_to_zero and halting without touching flags:
    ! - ieee_divide_by_zero and ieee_inexact must remain .true.
    ! - ieee_overflow must remain .false. (not re-raised)
    ! - ieee_invalid must remain .false.
    call ieee_set_modes(saved_a)
    call ieee_get_rounding_mode(rmode)
    if (rmode /= ieee_to_zero) error stop 1
    if (ieee_support_halting(ieee_invalid)) then
        call ieee_get_halting_mode(ieee_invalid, h)
        if (.not. h) error stop 2
    end if
    call ieee_get_flag(ieee_divide_by_zero, f_div)
    call ieee_get_flag(ieee_inexact, f_inex)
    call ieee_get_flag(ieee_overflow, f_ovf)
    call ieee_get_flag(ieee_invalid, f_inv)
    if (.not. f_div) error stop 3
    if (.not. f_inex) error stop 4
    if (f_ovf) error stop 5
    if (f_inv) error stop 6

    ! Restore default modes and clear flags
    call ieee_set_modes(saved_default)
    call ieee_set_flag(ieee_all, .false.)
    print *, "ok"
end program test_ieee_modes_02
