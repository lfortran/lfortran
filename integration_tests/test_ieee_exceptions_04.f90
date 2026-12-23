program test_ieee_exceptions_04
    ! F2018 17.11.44: X in IEEE_SUPPORT_FLAG(FLAG [, X]) may be a scalar or
    ! an array and the result is a scalar logical. Kept separate from
    ! test_ieee_exceptions_03 because gfortran rejects array X here.
    use, intrinsic :: iso_fortran_env, only: real32, real64
    use, intrinsic :: ieee_exceptions, only: ieee_invalid, ieee_overflow, &
        ieee_divide_by_zero, ieee_underflow, ieee_inexact, ieee_support_flag
    implicit none

    real(real32) :: a32(3)
    real(real64) :: a64(2, 2)
    logical :: ok

    a32 = 1.0_real32
    a64 = 1.0_real64

    ok = ieee_support_flag(ieee_invalid, a32)
    if (.not. ok) error stop 1
    ok = ieee_support_flag(ieee_overflow, a64)
    if (.not. ok) error stop 2
    if (.not. ieee_support_flag(ieee_divide_by_zero, a32)) error stop 3
    if (.not. ieee_support_flag(ieee_underflow, a64)) error stop 4
    if (.not. ieee_support_flag(ieee_inexact, a32)) error stop 5
    if (.not. ieee_support_flag(flag=ieee_divide_by_zero, x=a64)) error stop 6

    call test_via_ieee_arithmetic()
    print *, "ok"

contains

    subroutine test_via_ieee_arithmetic()
        use, intrinsic :: ieee_arithmetic, only: ieee_divide_by_zero, &
            ieee_overflow, ieee_support_flag
        real(real32) :: b32(2)
        real(real64) :: b64(2)
        b32 = 1.0_real32
        b64 = 1.0_real64
        if (.not. ieee_support_flag(ieee_divide_by_zero, b32)) error stop 7
        if (.not. ieee_support_flag(ieee_overflow, b64)) error stop 8
    end subroutine

end program
