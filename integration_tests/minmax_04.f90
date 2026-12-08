program minmax_04
    ! Symmetric IEEE 754 maxNum/minNum behavior for max/min with NaN in any
    ! argument position (including trailing NaN, compile-time folding, and
    ! real(16)). Registered as llvm-only because gfortran's trailing-NaN
    ! behavior is target-dependent (e.g. x86_64 vs arm64).
    use, intrinsic :: ieee_arithmetic, only: ieee_is_nan
    implicit none
    real(4), parameter :: qn4 = transfer(2143289344_4, 1.0_4)
    real(8), parameter :: qn8 = transfer(9221120237041090560_8, 1.0_8)
    real(16), parameter :: qn16 = real(qn8, 16)
    real(4), parameter :: fmax4_a = max(qn4, 1.0_4), fmax4_b = max(1.0_4, qn4)
    real(4), parameter :: fmin4_a = min(qn4, 1.0_4), fmin4_b = min(1.0_4, qn4)
    real(8), parameter :: fmax8_a = max(qn8, 1.0_8), fmax8_b = max(1.0_8, qn8)
    real(8), parameter :: fmin8_a = min(qn8, 1.0_8), fmin8_b = min(1.0_8, qn8)
    real(8), parameter :: fmax8_3 = max(1.0_8, 2.0_8, qn8)
    real(8), parameter :: fmin8_3 = min(2.0_8, 1.0_8, qn8)
    real(16), parameter :: fmax16_a = max(qn16, 1.0_16), fmax16_b = max(1.0_16, qn16)
    real(16), parameter :: fmin16_a = min(qn16, 1.0_16), fmin16_b = min(1.0_16, qn16)
    real(16), parameter :: fmax16_3 = max(1.0_16, 2.0_16, qn16)
    real(16), parameter :: fmin16_3 = min(2.0_16, 1.0_16, qn16)
    real(16), parameter :: fmax16_nn = max(qn16, qn16), fmin16_nn = min(qn16, qn16)

    real(4) :: z4, nan4, one4, two4
    real(8) :: z8, nan8, one8, two8
    real(8) :: a8(3), b8(3), r8(3)
    real(16) :: z16, nan16, one16, two16

    ! Compile-time constant folding
    if (fmax4_a /= 1.0_4 .or. fmax4_b /= 1.0_4) error stop 1
    if (fmin4_a /= 1.0_4 .or. fmin4_b /= 1.0_4) error stop 2
    if (fmax8_a /= 1.0_8 .or. fmax8_b /= 1.0_8) error stop 3
    if (fmin8_a /= 1.0_8 .or. fmin8_b /= 1.0_8) error stop 4
    if (fmax8_3 /= 2.0_8 .or. fmin8_3 /= 1.0_8) error stop 5
    if (fmax16_a /= 1.0_16 .or. fmax16_b /= 1.0_16) error stop 32
    if (fmin16_a /= 1.0_16 .or. fmin16_b /= 1.0_16) error stop 33
    if (fmax16_3 /= 2.0_16 .or. fmin16_3 /= 1.0_16) error stop 34
    if (fmax16_nn == fmax16_nn .or. fmin16_nn == fmin16_nn) error stop 35

    ! Runtime real(4) with NaN in second / last position
    z4 = 0.0_4
    nan4 = z4 / z4
    one4 = 1.0_4
    two4 = 2.0_4
    if (max(one4, nan4) /= one4) error stop 6
    if (min(one4, nan4) /= one4) error stop 7
    if (max(one4, two4, nan4) /= two4) error stop 8
    if (min(two4, one4, nan4) /= one4) error stop 9
    if (amax1(one4, nan4) /= one4) error stop 10
    if (amin1(one4, nan4) /= one4) error stop 11

    ! Runtime real(8) with NaN in second / last position
    z8 = 0.0_8
    nan8 = z8 / z8
    one8 = 1.0_8
    two8 = 2.0_8
    if (max(one8, nan8) /= one8) error stop 12
    if (min(one8, nan8) /= one8) error stop 13
    if (max(one8, two8, nan8) /= two8) error stop 14
    if (min(two8, one8, nan8) /= one8) error stop 15
    if (dmax1(one8, nan8) /= one8) error stop 16
    if (dmin1(one8, nan8) /= one8) error stop 17

    ! Function-call arguments with trailing NaN
    if (max(one8, make_nan8()) /= one8) error stop 18
    if (min(one8, make_nan8()) /= one8) error stop 19
    if (max(one8, two8, make_nan8()) /= two8) error stop 20
    if (min(two8, one8, make_nan8()) /= one8) error stop 21

    ! Elemental array evaluation with NaN in either operand
    a8 = [nan8, two8, nan8]
    b8 = [one8, nan8, nan8]
    r8 = max(a8, b8)
    if (r8(1) /= one8 .or. r8(2) /= two8 .or. .not. ieee_is_nan(r8(3))) error stop 22
    r8 = min(a8, b8)
    if (r8(1) /= one8 .or. r8(2) /= two8 .or. .not. ieee_is_nan(r8(3))) error stop 23

    ! Runtime real(16) with NaN in any position
    z16 = 0.0_16
    nan16 = z16 / z16
    one16 = 1.0_16
    two16 = 2.0_16
    if (max(nan16, one16) /= one16) error stop 24
    if (max(one16, nan16) /= one16) error stop 25
    if (min(nan16, one16) /= one16) error stop 26
    if (min(one16, nan16) /= one16) error stop 27
    if (max(nan16, one16, two16) /= two16) error stop 28
    if (min(nan16, two16, one16) /= one16) error stop 29
    if (max(nan16, nan16) == max(nan16, nan16)) error stop 30
    if (min(nan16, nan16) == min(nan16, nan16)) error stop 31

    print *, "ok"
contains
    real(8) function make_nan8()
        real(8) :: z
        z = 0.0_8
        make_nan8 = z / z
    end function make_nan8
end program minmax_04
