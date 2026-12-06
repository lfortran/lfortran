program math_llvm_intrinsics_02
    implicit none
    real(4) :: x4, t4, as4, ac4, at4, sh4, ch4, th4
    real(8) :: x8, t8, as8, ac8, at8, sh8, ch8, th8
    real(8) :: arr(3), res(3)

    x4 = 0.5_4
    call eval_r4(x4, t4, as4, ac4, at4, sh4, ch4, th4)
    if (abs(t4 - 1.09260498_4) > 1.0e-5_4) error stop 1
    if (abs(as4 - 0.52359878_4) > 1.0e-5_4) error stop 2
    if (abs(ac4 - 1.04719755_4) > 1.0e-5_4) error stop 3
    if (abs(at4 - 0.46364761_4) > 1.0e-5_4) error stop 4
    if (abs(sh4 - 0.52109531_4) > 1.0e-5_4) error stop 5
    if (abs(ch4 - 1.12762597_4) > 1.0e-5_4) error stop 6
    if (abs(th4 - 0.46211716_4) > 1.0e-5_4) error stop 7

    x8 = 0.5_8
    call eval_r8(x8, t8, as8, ac8, at8, sh8, ch8, th8)
    if (abs(t8 - 1.0926049796875810_8) > 1.0e-12_8) error stop 8
    if (abs(as8 - 0.5235987755982989_8) > 1.0e-12_8) error stop 9
    if (abs(ac8 - 1.0471975511965979_8) > 1.0e-12_8) error stop 10
    if (abs(at8 - 0.4636476090008061_8) > 1.0e-12_8) error stop 11
    if (abs(sh8 - 0.5210953054937474_8) > 1.0e-12_8) error stop 12
    if (abs(ch8 - 1.1276259652063807_8) > 1.0e-12_8) error stop 13
    if (abs(th8 - 0.4621171572600098_8) > 1.0e-12_8) error stop 14

    ! Test associate-name pointer arguments
    associate(p8 => x8)
        if (abs(2.0_8 * tan(p8) - t8) > 1.0e-12_8) error stop 15
        if (abs(asin(p8) - as8) > 1.0e-12_8) error stop 16
        if (abs(acos(p8) - ac8) > 1.0e-12_8) error stop 17
        if (abs(atan(p8) - at8) > 1.0e-12_8) error stop 18
        if (abs(sinh(p8) - sh8) > 1.0e-12_8) error stop 19
        if (abs(cosh(p8) - ch8) > 1.0e-12_8) error stop 20
        if (abs(tanh(p8) - th8) > 1.0e-12_8) error stop 21
    end associate

    ! Test elemental array calls
    arr = [0.0_8, 0.5_8, -0.5_8]
    res = tanh(arr)
    if (abs(res(1) - 0.0_8) > 1.0e-12_8) error stop 22
    if (abs(res(2) - th8) > 1.0e-12_8) error stop 23
    if (abs(res(3) + th8) > 1.0e-12_8) error stop 24

    print *, "ok"
contains
    subroutine eval_r4(x, t, as, ac, at, sh, ch, th)
        real(4), intent(in) :: x
        real(4), intent(out) :: t, as, ac, at, sh, ch, th
        t = tan(x) + tan(x)
        as = asin(x)
        ac = acos(x)
        at = atan(x)
        sh = sinh(x)
        ch = cosh(x)
        th = tanh(x)
    end subroutine

    subroutine eval_r8(x, t, as, ac, at, sh, ch, th)
        real(8), intent(in) :: x
        real(8), intent(out) :: t, as, ac, at, sh, ch, th
        t = tan(x) + tan(x)
        as = asin(x)
        ac = acos(x)
        at = atan(x)
        sh = sinh(x)
        ch = cosh(x)
        th = tanh(x)
    end subroutine
end program
