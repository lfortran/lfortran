! Test ieee_next_after for real128 and mixed real kinds (Fortran 2003/2018)
program test_ieee_next_02
    use, intrinsic :: ieee_arithmetic, only: ieee_next_after
    use, intrinsic :: iso_fortran_env, only: real32, real64, real128
    implicit none

    call test_real128()
    call test_mixed_kinds()
    print *, "All test_ieee_next_02 tests passed!"

contains

    subroutine test_real128()
        real(real128) :: x, y, r
        real(real128) :: va(2), vb(2), vr(2)

        ! Toward larger value
        x = 1.0_real128
        r = ieee_next_after(x, 2.0_real128)
        if (r <= x) error stop "real128 next_after toward larger failed"
        if (r - x /= spacing(x)) error stop "real128 spacing mismatch"

        ! Toward smaller value and inverse property
        r = ieee_next_after(r, 0.0_real128)
        if (r /= x) error stop "real128 inverse property failed"

        r = ieee_next_after(x, 0.0_real128)
        if (r >= x) error stop "real128 next_after toward smaller failed"

        ! Same value returns x
        r = ieee_next_after(x, x)
        if (r /= x) error stop "real128 next_after(x, x) failed"

        ! Stepping toward -huge(x) and +huge(x) (fassert pattern)
        r = ieee_next_after(x, -huge(x))
        if (r >= x) error stop "real128 toward -huge failed"
        r = ieee_next_after(x, huge(x))
        if (r <= x) error stop "real128 toward +huge failed"
        r = ieee_next_after(-huge(x), -huge(x))
        if (r /= -huge(x)) error stop "real128 at -huge failed"
        r = ieee_next_after(huge(x), huge(x))
        if (r /= huge(x)) error stop "real128 at +huge failed"

        ! Subnormals around zero
        x = 0.0_real128
        r = ieee_next_after(x, 1.0_real128)
        if (r <= 0.0_real128) error stop "real128 0 -> +1 failed"
        r = ieee_next_after(r, 0.0_real128)
        if (r /= 0.0_real128) error stop "real128 +subnormal -> 0 failed"

        r = ieee_next_after(x, -1.0_real128)
        if (r >= 0.0_real128) error stop "real128 0 -> -1 failed"
        r = ieee_next_after(r, 0.0_real128)
        if (r /= 0.0_real128) error stop "real128 -subnormal -> 0 failed"

        ! Elemental array usage
        va = [1.0_real128, -1.0_real128]
        vb = [2.0_real128, -2.0_real128]
        vr = ieee_next_after(va, vb)
        if (vr(1) <= va(1) .or. vr(2) >= va(2)) error stop "real128 array failed"
    end subroutine

    subroutine test_mixed_kinds()
        real(real32) :: x32, r32
        real(real64) :: x64, r64
        real(real128) :: x128, r128

        ! real32 with real64 direction
        x32 = 1.0_real32
        r32 = ieee_next_after(x32, 2.0_real64)
        if (r32 /= ieee_next_after(x32, 2.0_real32)) error stop "real32/real64 up failed"

        r32 = ieee_next_after(x32, 0.0_real64)
        if (r32 /= ieee_next_after(x32, 0.0_real32)) error stop "real32/real64 down failed"

        r32 = ieee_next_after(x32, 1.0_real64)
        if (r32 /= x32) error stop "real32/real64 equal failed"

        ! real64 with real32 direction
        x64 = 1.0_real64
        r64 = ieee_next_after(x64, 2.0_real32)
        if (r64 /= ieee_next_after(x64, 2.0_real64)) error stop "real64/real32 up failed"

        r64 = ieee_next_after(x64, 0.0_real32)
        if (r64 /= ieee_next_after(x64, 0.0_real64)) error stop "real64/real32 down failed"

        r64 = ieee_next_after(x64, 1.0_real32)
        if (r64 /= x64) error stop "real64/real32 equal failed"

        ! real32 with real128 direction
        r32 = ieee_next_after(x32, 2.0_real128)
        if (r32 /= ieee_next_after(x32, 2.0_real32)) error stop "real32/real128 up failed"

        r32 = ieee_next_after(x32, 0.0_real128)
        if (r32 /= ieee_next_after(x32, 0.0_real32)) error stop "real32/real128 down failed"

        ! real64 with real128 direction
        r64 = ieee_next_after(x64, 2.0_real128)
        if (r64 /= ieee_next_after(x64, 2.0_real64)) error stop "real64/real128 up failed"

        r64 = ieee_next_after(x64, 0.0_real128)
        if (r64 /= ieee_next_after(x64, 0.0_real64)) error stop "real64/real128 down failed"

        r64 = ieee_next_after(x64, 1.0_real128)
        if (r64 /= x64) error stop "real64/real128 equal failed"

        ! real128 with real32 and real64 directions
        x128 = 1.0_real128
        r128 = ieee_next_after(x128, 2.0_real32)
        if (r128 /= ieee_next_after(x128, 2.0_real128)) error stop "real128/real32 up failed"

        r128 = ieee_next_after(x128, 0.0_real64)
        if (r128 /= ieee_next_after(x128, 0.0_real128)) error stop "real128/real64 down failed"

        r128 = ieee_next_after(x128, 1.0_real64)
        if (r128 /= x128) error stop "real128/real64 equal failed"
    end subroutine

end program test_ieee_next_02
