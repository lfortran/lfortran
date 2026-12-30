program test_ieee_halting_mode_01
    use, intrinsic :: ieee_exceptions
    implicit none

    logical :: h, h_other
    logical :: h_usual(3), h_all(5)

    ! Default halting mode should be .false. for all standard flags
    call ieee_get_halting_mode(ieee_all, h_all)
    if (any(h_all)) error stop 1

    ! Test each of the 5 standard IEEE flags individually
    call check_single_flag(ieee_invalid, ieee_overflow, 10)
    call check_single_flag(ieee_overflow, ieee_divide_by_zero, 20)
    call check_single_flag(ieee_divide_by_zero, ieee_overflow, 30)
    call check_single_flag(ieee_underflow, ieee_overflow, 40)
    call check_single_flag(ieee_inexact, ieee_overflow, 50)

    ! Test elemental array calls with ieee_usual
    if (ieee_support_halting(ieee_overflow) .and. &
            ieee_support_halting(ieee_divide_by_zero) .and. &
            ieee_support_halting(ieee_invalid)) then
        call ieee_set_halting_mode(ieee_usual, .true.)
        call ieee_get_halting_mode(ieee_usual, h_usual)
        if (.not. all(h_usual)) error stop 60

        call ieee_set_halting_mode(ieee_usual, [.true., .false., .true.])
        call ieee_get_halting_mode(ieee_usual, h_usual)
        if (.not. h_usual(1) .or. h_usual(2) .or. .not. h_usual(3)) error stop 61

        call ieee_set_halting_mode(ieee_usual, .false.)
        call ieee_get_halting_mode(ieee_usual, h_usual)
        if (any(h_usual)) error stop 62
    end if

    ! Test via ieee_arithmetic re-export
    call test_via_ieee_arithmetic()

    ! Test inside a pure subroutine
    call test_in_pure(h, h_other)
    if (ieee_support_halting(ieee_overflow)) then
        if (.not. h .or. h_other) error stop 70
    end if

    print *, "halting supported (overflow):", ieee_support_halting(ieee_overflow)
    print *, "ok"

contains

    subroutine check_single_flag(flag, other_flag, err_base)
        type(ieee_flag_type), intent(in) :: flag, other_flag
        integer, intent(in) :: err_base
        logical :: h_on, h_off, h_other_val

        if (.not. ieee_support_halting(flag)) return

        call ieee_set_flag(flag, .false.)
        call ieee_set_halting_mode(flag, .true.)
        call ieee_get_halting_mode(flag, h_on)
        call ieee_get_halting_mode(other_flag, h_other_val)
        call ieee_set_halting_mode(flag, .false.)
        call ieee_get_halting_mode(flag, h_off)

        if (.not. h_on) error stop err_base + 1
        if (h_other_val) error stop err_base + 2
        if (h_off) error stop err_base + 3
    end subroutine

    subroutine test_via_ieee_arithmetic()
        use, intrinsic :: ieee_arithmetic, only: ieee_overflow, &
            ieee_get_halting_mode, ieee_set_halting_mode, ieee_support_halting
        logical :: h1, h2
        if (.not. ieee_support_halting(ieee_overflow)) return
        call ieee_set_halting_mode(ieee_overflow, .true.)
        call ieee_get_halting_mode(ieee_overflow, h1)
        call ieee_set_halting_mode(ieee_overflow, .false.)
        call ieee_get_halting_mode(ieee_overflow, h2)
        if (.not. h1) error stop 80
        if (h2) error stop 81
    end subroutine

    pure subroutine test_in_pure(h_on, h_off)
        logical, intent(out) :: h_on, h_off
        if (.not. ieee_support_halting(ieee_overflow)) then
            h_on = .false.
            h_off = .false.
            return
        end if
        call ieee_set_halting_mode(ieee_overflow, .true.)
        call ieee_get_halting_mode(ieee_overflow, h_on)
        call ieee_set_halting_mode(ieee_overflow, .false.)
        call ieee_get_halting_mode(ieee_overflow, h_off)
    end subroutine

end program
