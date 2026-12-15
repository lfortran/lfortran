program test_ieee_fma
    use, intrinsic :: ieee_arithmetic, only: ieee_fma
    use, intrinsic :: iso_fortran_env, only: real32, real64, real128
    implicit none

    call test_real32()
    call test_real64()
    call test_real128()
    call test_unqualified_use()
    print *, "All ieee_fma tests passed!"

contains

    subroutine test_real32()
        real(real32) :: a, b, c, r
        real(real32) :: va(3), vb(3), vc(3), vr(3)

        ! Basic scalar
        a = 1.5_real32
        b = 2.0_real32
        c = 3.0_real32
        r = ieee_fma(a, b, c)
        if (r /= 6.0_real32) error stop "real32 basic failed"

        ! Keyword arguments
        r = ieee_fma(c=c, a=a, b=b)
        if (r /= 6.0_real32) error stop "real32 keyword args failed"

        ! Single-rounding FMA semantics:
        ! (1 + 2^-12)^2 - (1 + 2^-11) = 2^-24 exactly.
        ! Separate multiply+add rounds (1 + 2^-12)^2 to 1 + 2^-11, yielding 0.
        a = 1.0_real32 + 2.0_real32**(-12)
        b = a
        c = -(1.0_real32 + 2.0_real32**(-11))
        r = ieee_fma(a, b, c)
        if (r /= 2.0_real32**(-24)) error stop "real32 single-rounding failed"

        ! Intermediate product overflow avoided by FMA:
        ! 2^64 * 2^64 = 2^128 overflows binary32, but 2^128 - 2^127 = 2^127 is finite.
        a = 2.0_real32**64
        b = 2.0_real32**64
        c = -2.0_real32**127
        r = ieee_fma(a, b, c)
        if (r /= 2.0_real32**127) error stop "real32 overflow avoidance failed"

        ! Elemental array usage
        va = [1.5_real32, -2.0_real32, 0.5_real32]
        vb = [2.0_real32,  3.5_real32, 4.0_real32]
        vc = [3.0_real32,  1.0_real32, -2.0_real32]
        vr = ieee_fma(va, vb, vc)
        if (vr(1) /= 6.0_real32 .or. vr(2) /= -6.0_real32 .or. vr(3) /= 0.0_real32) then
            error stop "real32 array failed"
        end if

        ! Mixed array and scalar
        vr = ieee_fma(va, 2.0_real32, 1.0_real32)
        if (vr(1) /= 4.0_real32 .or. vr(2) /= -3.0_real32 .or. vr(3) /= 2.0_real32) then
            error stop "real32 mixed array/scalar failed"
        end if
    end subroutine

    subroutine test_real64()
        real(real64) :: a, b, c, r
        real(real64) :: va(3), vb(3), vc(3), vr(3)

        ! Basic scalar
        a = 1.5_real64
        b = 2.0_real64
        c = 3.0_real64
        r = ieee_fma(a, b, c)
        if (r /= 6.0_real64) error stop "real64 basic failed"

        ! Keyword arguments
        r = ieee_fma(b=b, c=c, a=a)
        if (r /= 6.0_real64) error stop "real64 keyword args failed"

        ! Single-rounding FMA semantics:
        ! (1 + 2^-27)^2 - (1 + 2^-26) = 2^-54 exactly.
        a = 1.0_real64 + 2.0_real64**(-27)
        b = a
        c = -(1.0_real64 + 2.0_real64**(-26))
        r = ieee_fma(a, b, c)
        if (r /= 2.0_real64**(-54)) error stop "real64 single-rounding failed"

        ! Intermediate product overflow avoided by FMA:
        ! 2^512 * 2^512 = 2^1024 overflows binary64, but 2^1024 - 2^1023 = 2^1023 is finite.
        a = 2.0_real64**512
        b = 2.0_real64**512
        c = -2.0_real64**1023
        r = ieee_fma(a, b, c)
        if (r /= 2.0_real64**1023) error stop "real64 overflow avoidance failed"

        ! Elemental array usage
        va = [1.5_real64, -2.0_real64, 0.5_real64]
        vb = [2.0_real64,  3.5_real64, 4.0_real64]
        vc = [3.0_real64,  1.0_real64, -2.0_real64]
        vr = ieee_fma(va, vb, vc)
        if (vr(1) /= 6.0_real64 .or. vr(2) /= -6.0_real64 .or. vr(3) /= 0.0_real64) then
            error stop "real64 array failed"
        end if
    end subroutine

    subroutine test_real128()
        real(real128) :: a, b, c, r
        real(real128) :: va(2), vb(2), vc(2), vr(2)

        ! Basic scalar
        a = 1.5_real128
        b = 2.0_real128
        c = 3.0_real128
        r = ieee_fma(a, b, c)
        if (r /= 6.0_real128) error stop "real128 basic failed"

        ! Keyword arguments
        r = ieee_fma(c=c, b=b, a=a)
        if (r /= 6.0_real128) error stop "real128 keyword args failed"

        ! Single-rounding FMA semantics:
        ! (1 + 2^-57)^2 - (1 + 2^-56) = 2^-114 exactly.
        a = 1.0_real128 + 2.0_real128**(-57)
        b = a
        c = -(1.0_real128 + 2.0_real128**(-56))
        r = ieee_fma(a, b, c)
        if (r /= 2.0_real128**(-114)) error stop "real128 single-rounding failed"

        ! Half-ULP tie-to-even rounding on cancellation:
        ! (2 - 2^-112)^2 - 4 = -(2^-110 - 2^-224), exact midpoint between
        ! -(2^-110 - 2^-223) (odd) and -2^-110 (even).
        a = 2.0_real128 - 2.0_real128**(-112)
        b = a
        c = -4.0_real128
        r = ieee_fma(a, b, c)
        if (r /= -2.0_real128**(-110)) error stop "real128 half-ulp tie-to-even failed"

        ! Intermediate product overflow avoided by FMA:
        ! 2^8192 * 2^8192 = 2^16384 overflows binary128, but 2^16384 - 2^16383 = 2^16383 is finite.
        a = 2.0_real128**8192
        b = 2.0_real128**8192
        c = -2.0_real128**16383
        r = ieee_fma(a, b, c)
        if (r /= 2.0_real128**16383) error stop "real128 overflow avoidance failed"

        ! Elemental array usage
        va = [1.5_real128, -2.0_real128]
        vb = [2.0_real128,  3.5_real128]
        vc = [3.0_real128,  1.0_real128]
        vr = ieee_fma(va, vb, vc)
        if (vr(1) /= 6.0_real128 .or. vr(2) /= -6.0_real128) then
            error stop "real128 array failed"
        end if
    end subroutine

    subroutine test_unqualified_use()
        use, intrinsic :: ieee_arithmetic
        real(real64) :: r
        r = ieee_fma(1.5_real64, 2.0_real64, 3.0_real64)
        if (r /= 6.0_real64) error stop "unqualified use failed"
    end subroutine

end program test_ieee_fma
