program test_ieee_exceptions_03
    use, intrinsic :: iso_fortran_env, only: real32, real64
    use, intrinsic :: ieee_exceptions, only: ieee_flag_type, &
        ieee_invalid, ieee_overflow, ieee_divide_by_zero, &
        ieee_underflow, ieee_inexact, &
        ieee_support_flag, ieee_support_halting
    implicit none

    real(real32) :: x32
    real(real64) :: x64
    logical :: h

    x32 = 1.0_real32
    x64 = 1.0_real64

    ! Without optional X argument
    if (.not. ieee_support_flag(ieee_invalid)) error stop 1
    if (.not. ieee_support_flag(ieee_overflow)) error stop 2
    if (.not. ieee_support_flag(ieee_divide_by_zero)) error stop 3
    if (.not. ieee_support_flag(ieee_underflow)) error stop 4
    if (.not. ieee_support_flag(ieee_inexact)) error stop 5

    ! With real32 scalar X
    if (.not. ieee_support_flag(ieee_invalid, x32)) error stop 6
    if (.not. ieee_support_flag(ieee_overflow, x32)) error stop 7
    if (.not. ieee_support_flag(ieee_divide_by_zero, x32)) error stop 8
    if (.not. ieee_support_flag(ieee_underflow, x32)) error stop 9
    if (.not. ieee_support_flag(ieee_inexact, x32)) error stop 10

    ! With real64 scalar X
    if (.not. ieee_support_flag(ieee_invalid, x64)) error stop 11
    if (.not. ieee_support_flag(ieee_overflow, x64)) error stop 12
    if (.not. ieee_support_flag(ieee_divide_by_zero, x64)) error stop 13
    if (.not. ieee_support_flag(ieee_underflow, x64)) error stop 14
    if (.not. ieee_support_flag(ieee_inexact, x64)) error stop 15

    ! Keyword arguments
    if (.not. ieee_support_flag(flag=ieee_divide_by_zero, x=x64)) error stop 16
    if (.not. ieee_support_flag(flag=ieee_invalid, x=x32)) error stop 17

    ! ieee_support_halting is also defined in ieee_exceptions
    h = ieee_support_halting(ieee_divide_by_zero)
    if (h .and. .not. h) error stop 18

    call test_via_ieee_arithmetic()
    print *, "ok"

contains

    subroutine test_via_ieee_arithmetic()
        use, intrinsic :: ieee_arithmetic, only: ieee_divide_by_zero, &
            ieee_overflow, ieee_support_flag, ieee_support_halting
        real(real32) :: s32
        real(real64) :: s64
        logical :: h2
        s32 = 1.0_real32
        s64 = 1.0_real64
        if (.not. ieee_support_flag(ieee_divide_by_zero)) error stop 19
        if (.not. ieee_support_flag(ieee_divide_by_zero, s32)) error stop 20
        if (.not. ieee_support_flag(ieee_overflow, s64)) error stop 21
        h2 = ieee_support_halting(ieee_overflow)
        if (h2 .and. .not. h2) error stop 22
    end subroutine

end program
