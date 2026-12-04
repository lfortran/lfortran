program math_llvm_intrinsics_01
    implicit none
    real(4) :: x4, a4, b4, c4, d4
    real(8) :: x8, a8, b8, c8, d8
    real(8) :: arr(3), res(3)

    x4 = 2.5_4
    call eval_r4(x4, a4, b4, c4, d4)
    if (abs(a4 - 0.91629076_4) > 1.0e-5_4) error stop 1
    if (abs(b4 - 0.79588002_4) > 1.0e-5_4) error stop 2
    if (abs(c4 - 0.59847212_4) > 1.0e-5_4) error stop 3
    if (abs(d4 - (-0.80114362_4)) > 1.0e-5_4) error stop 4

    x8 = 2.5_8
    call eval_r8(x8, a8, b8, c8, d8)
    if (abs(a8 - 0.9162907318741551_8) > 1.0e-12_8) error stop 5
    if (abs(b8 - 0.7958800173440752_8) > 1.0e-12_8) error stop 6
    if (abs(c8 - 0.5984721441039564_8) > 1.0e-12_8) error stop 7
    if (abs(d8 - (-0.8011436155469337_8)) > 1.0e-12_8) error stop 8

    ! Test associate-name pointer arguments
    associate(p8 => x8)
        if (abs(log(p8) - a8) > 1.0e-12_8) error stop 9
        if (abs(2.0_8 * log10(p8) - b8) > 1.0e-12_8) error stop 10
        if (abs(sin(p8) - c8) > 1.0e-12_8) error stop 11
        if (abs(cos(p8) - d8) > 1.0e-12_8) error stop 12
    end associate

    ! Test elemental array calls
    arr = [1.0_8, 10.0_8, 100.0_8]
    res = log10(arr)
    if (abs(res(1) - 0.0_8) > 1.0e-12_8) error stop 13
    if (abs(res(2) - 1.0_8) > 1.0e-12_8) error stop 14
    if (abs(res(3) - 2.0_8) > 1.0e-12_8) error stop 15

    print *, "ok"
contains
    subroutine eval_r4(x, a, b, c, d)
        real(4), intent(in) :: x
        real(4), intent(out) :: a, b, c, d
        a = log(x)
        b = log10(x) + log10(x)
        c = sin(x)
        d = cos(x)
    end subroutine

    subroutine eval_r8(x, a, b, c, d)
        real(8), intent(in) :: x
        real(8), intent(out) :: a, b, c, d
        a = log(x)
        b = log10(x) + log10(x)
        c = sin(x)
        d = cos(x)
    end subroutine
end program
