program test_ieee_flag_01
    use, intrinsic :: ieee_exceptions
    implicit none

    real(4) :: x32
    real(8) :: x64
    real(8), volatile :: a, b, c
    logical :: f, f_all(5), f_usual(3), f_on, f_off

    x32 = 1.0
    x64 = 1.0d0

    ! Ensure halting is off for all flags
    call ieee_set_halting_mode(ieee_all, .false.)

    ! Query support for all 5 standard IEEE flags
    if (.not. ieee_support_flag(ieee_invalid)) error stop 1
    if (.not. ieee_support_flag(ieee_overflow)) error stop 2
    if (.not. ieee_support_flag(ieee_divide_by_zero)) error stop 3
    if (.not. ieee_support_flag(ieee_underflow)) error stop 4
    if (.not. ieee_support_flag(ieee_inexact)) error stop 5
    if (.not. ieee_support_flag(ieee_divide_by_zero, x32)) error stop 6
    if (.not. ieee_support_flag(ieee_inexact, x64)) error stop 7

    ! Clear all flags and verify all are quiet
    call ieee_set_flag(ieee_all, .false.)
    call ieee_get_flag(ieee_all, f_all)
    if (any(f_all)) error stop 8

    ! Test setting and clearing each of the 5 standard flags individually
    call check_single_flag(ieee_invalid, ieee_divide_by_zero, 10)
    call check_single_flag(ieee_overflow, ieee_invalid, 20)
    call check_single_flag(ieee_divide_by_zero, ieee_invalid, 30)
    call check_single_flag(ieee_underflow, ieee_invalid, 40)
    call check_single_flag(ieee_inexact, ieee_invalid, 50)

    ! Test elemental array calls with ieee_usual and ieee_all
    call ieee_set_flag(ieee_all, .false.)
    call ieee_set_flag(ieee_usual, [.true., .false., .true.])
    call ieee_get_flag(ieee_usual, f_usual)
    if (.not. f_usual(1) .or. f_usual(2) .or. .not. f_usual(3)) error stop 60

    call ieee_set_flag(ieee_all, .true.)
    call ieee_get_flag(ieee_all, f_all)
    if (.not. all(f_all)) error stop 61

    call ieee_set_flag(ieee_all, .false.)
    call ieee_get_flag(ieee_all, f_all)
    if (any(f_all)) error stop 62

    ! Hardware-raised ieee_inexact: 1.0 / 3.0
    call ieee_set_flag(ieee_all, .false.)
    a = 1.0d0
    b = 3.0d0
    c = a / b
    call ieee_get_flag(ieee_inexact, f)
    if (.not. f) error stop 70
    call ieee_get_flag(ieee_divide_by_zero, f)
    if (f) error stop 71

    ! Hardware-raised ieee_divide_by_zero: 1.0 / 0.0
    call ieee_set_flag(ieee_all, .false.)
    a = 1.0d0
    b = 0.0d0
    c = a / b
    call ieee_get_flag(ieee_divide_by_zero, f)
    if (.not. f) error stop 72

    ! Hardware-raised ieee_overflow: huge * 2.0
    call ieee_set_flag(ieee_all, .false.)
    a = huge(1.0d0)
    b = 2.0d0
    c = a * b
    call ieee_get_flag(ieee_overflow, f)
    if (.not. f) error stop 73

    ! Hardware-raised ieee_invalid: 0.0 / 0.0
    call ieee_set_flag(ieee_all, .false.)
    a = 0.0d0
    b = 0.0d0
    c = a / b
    call ieee_get_flag(ieee_invalid, f)
    if (.not. f) error stop 74

    ! Hardware-raised ieee_underflow: tiny * 1.0e-10
    call ieee_set_flag(ieee_all, .false.)
    a = tiny(1.0d0)
    b = 1.0d-10
    c = a * b
    call ieee_get_flag(ieee_underflow, f)
    if (.not. f) error stop 75

    ! Hardware-raised ieee_inexact with non-volatile arguments (tests --fast)
    call check_hw_inexact(1.0d0, 3.0d0)

    ! Test via ieee_arithmetic re-export
    call test_via_ieee_arithmetic()

    ! Test inside a pure subroutine
    call test_in_pure(f_on, f_off)
    if (.not. f_on .or. f_off) error stop 90

    ! Clean up all flags
    call ieee_set_flag(ieee_all, .false.)
    print *, "ok"

contains

    subroutine check_single_flag(flag, other_flag, err_base)
        type(ieee_flag_type), intent(in) :: flag, other_flag
        integer, intent(in) :: err_base
        logical :: v_on, v_off, v_other

        call ieee_set_flag(ieee_all, .false.)
        call ieee_set_flag(flag, .true.)
        call ieee_get_flag(flag, v_on)
        call ieee_get_flag(other_flag, v_other)
        call ieee_set_flag(flag, .false.)
        call ieee_get_flag(flag, v_off)

        if (.not. v_on) error stop err_base + 1
        if (v_other) error stop err_base + 2
        if (v_off) error stop err_base + 3
    end subroutine

    subroutine check_hw_inexact(u, v)
        real(8), intent(in) :: u, v
        real(8) :: res
        logical :: raised

        call ieee_set_flag(ieee_inexact, .false.)
        res = u / v
        call ieee_get_flag(ieee_inexact, raised)
        if (.not. raised) error stop 80
        if (res <= 0.0d0) error stop 81
    end subroutine

    subroutine test_via_ieee_arithmetic()
        use, intrinsic :: ieee_arithmetic, only: ieee_divide_by_zero, &
            ieee_get_flag, ieee_set_flag, ieee_support_flag
        logical :: f1, f2
        if (.not. ieee_support_flag(ieee_divide_by_zero)) error stop 85
        call ieee_set_flag(ieee_divide_by_zero, .true.)
        call ieee_get_flag(ieee_divide_by_zero, f1)
        call ieee_set_flag(ieee_divide_by_zero, .false.)
        call ieee_get_flag(ieee_divide_by_zero, f2)
        if (.not. f1) error stop 86
        if (f2) error stop 87
    end subroutine

    pure subroutine test_in_pure(v_on, v_off)
        logical, intent(out) :: v_on, v_off
        call ieee_set_flag(ieee_divide_by_zero, .true.)
        call ieee_get_flag(ieee_divide_by_zero, v_on)
        call ieee_set_flag(ieee_divide_by_zero, .false.)
        call ieee_get_flag(ieee_divide_by_zero, v_off)
    end subroutine

end program test_ieee_flag_01
