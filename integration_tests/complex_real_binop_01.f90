program complex_real_binop_01
    implicit none
    integer, parameter :: sp = kind(1.0)
    integer, parameter :: dp = kind(1.0d0)

    call test_sp_scalar(cmplx(3.0_sp, -4.0_sp, kind=sp), 2.5_sp, 5)
    call test_dp_scalar(cmplx(3.0_dp, -4.0_dp, kind=dp), 2.5_dp, 5)
    call test_mixed_kinds(cmplx(3.0_sp, -4.0_sp, kind=sp), 2.5_dp, &
                          cmplx(3.0_dp, -4.0_dp, kind=dp), 2.5_sp)
    call test_array_scaling(16, 0.25_dp, 2.0_dp)

contains

    subroutine test_sp_scalar(z, r, k)
        complex(sp), intent(in) :: z
        real(sp), intent(in) :: r
        integer, intent(in) :: k
        complex(sp) :: res
        real(sp), parameter :: tol = 1.0e-6_sp

        res = z + r
        if (abs(real(res) - 5.5_sp) > tol .or. abs(aimag(res) - (-4.0_sp)) > tol) error stop 1
        res = r + z
        if (abs(real(res) - 5.5_sp) > tol .or. abs(aimag(res) - (-4.0_sp)) > tol) error stop 2

        res = z - r
        if (abs(real(res) - 0.5_sp) > tol .or. abs(aimag(res) - (-4.0_sp)) > tol) error stop 3
        res = r - z
        if (abs(real(res) - (-0.5_sp)) > tol .or. abs(aimag(res) - 4.0_sp) > tol) error stop 4

        res = z * r
        if (abs(real(res) - 7.5_sp) > tol .or. abs(aimag(res) - (-10.0_sp)) > tol) error stop 5
        res = r * z
        if (abs(real(res) - 7.5_sp) > tol .or. abs(aimag(res) - (-10.0_sp)) > tol) error stop 6

        res = z / r
        if (abs(real(res) - 1.2_sp) > tol .or. abs(aimag(res) - (-1.6_sp)) > tol) error stop 7
        res = r / z
        if (abs(real(res) - 0.3_sp) > tol .or. abs(aimag(res) - 0.4_sp) > tol) error stop 8

        ! Integer operands
        res = z + k
        if (abs(real(res) - 8.0_sp) > tol .or. abs(aimag(res) - (-4.0_sp)) > tol) error stop 9
        res = k + z
        if (abs(real(res) - 8.0_sp) > tol .or. abs(aimag(res) - (-4.0_sp)) > tol) error stop 10
        res = z - k
        if (abs(real(res) - (-2.0_sp)) > tol .or. abs(aimag(res) - (-4.0_sp)) > tol) error stop 11
        res = k - z
        if (abs(real(res) - 2.0_sp) > tol .or. abs(aimag(res) - 4.0_sp) > tol) error stop 12
        res = z * k
        if (abs(real(res) - 15.0_sp) > tol .or. abs(aimag(res) - (-20.0_sp)) > tol) error stop 13
        res = k * z
        if (abs(real(res) - 15.0_sp) > tol .or. abs(aimag(res) - (-20.0_sp)) > tol) error stop 14
        res = z / k
        if (abs(real(res) - 0.6_sp) > tol .or. abs(aimag(res) - (-0.8_sp)) > tol) error stop 15
        res = k / z
        if (abs(real(res) - 0.6_sp) > tol .or. abs(aimag(res) - 0.8_sp) > tol) error stop 16
    end subroutine test_sp_scalar

    subroutine test_dp_scalar(z, r, k)
        complex(dp), intent(in) :: z
        real(dp), intent(in) :: r
        integer, intent(in) :: k
        complex(dp) :: res
        real(dp), parameter :: tol = 1.0e-12_dp

        res = z + r
        if (abs(real(res, kind=dp) - 5.5_dp) > tol .or. abs(aimag(res) - (-4.0_dp)) > tol) error stop 21
        res = r + z
        if (abs(real(res, kind=dp) - 5.5_dp) > tol .or. abs(aimag(res) - (-4.0_dp)) > tol) error stop 22

        res = z - r
        if (abs(real(res, kind=dp) - 0.5_dp) > tol .or. abs(aimag(res) - (-4.0_dp)) > tol) error stop 23
        res = r - z
        if (abs(real(res, kind=dp) - (-0.5_dp)) > tol .or. abs(aimag(res) - 4.0_dp) > tol) error stop 24

        res = z * r
        if (abs(real(res, kind=dp) - 7.5_dp) > tol .or. abs(aimag(res) - (-10.0_dp)) > tol) error stop 25
        res = r * z
        if (abs(real(res, kind=dp) - 7.5_dp) > tol .or. abs(aimag(res) - (-10.0_dp)) > tol) error stop 26

        res = z / r
        if (abs(real(res, kind=dp) - 1.2_dp) > tol .or. abs(aimag(res) - (-1.6_dp)) > tol) error stop 27
        res = r / z
        if (abs(real(res, kind=dp) - 0.3_dp) > tol .or. abs(aimag(res) - 0.4_dp) > tol) error stop 28

        ! Integer operands
        res = z + k
        if (abs(real(res, kind=dp) - 8.0_dp) > tol .or. abs(aimag(res) - (-4.0_dp)) > tol) error stop 29
        res = k + z
        if (abs(real(res, kind=dp) - 8.0_dp) > tol .or. abs(aimag(res) - (-4.0_dp)) > tol) error stop 30
        res = z - k
        if (abs(real(res, kind=dp) - (-2.0_dp)) > tol .or. abs(aimag(res) - (-4.0_dp)) > tol) error stop 31
        res = k - z
        if (abs(real(res, kind=dp) - 2.0_dp) > tol .or. abs(aimag(res) - 4.0_dp) > tol) error stop 32
        res = z * k
        if (abs(real(res, kind=dp) - 15.0_dp) > tol .or. abs(aimag(res) - (-20.0_dp)) > tol) error stop 33
        res = k * z
        if (abs(real(res, kind=dp) - 15.0_dp) > tol .or. abs(aimag(res) - (-20.0_dp)) > tol) error stop 34
        res = z / k
        if (abs(real(res, kind=dp) - 0.6_dp) > tol .or. abs(aimag(res) - (-0.8_dp)) > tol) error stop 35
        res = k / z
        if (abs(real(res, kind=dp) - 0.6_dp) > tol .or. abs(aimag(res) - 0.8_dp) > tol) error stop 36
    end subroutine test_dp_scalar

    subroutine test_mixed_kinds(z4, r8, z8, r4)
        complex(sp), intent(in) :: z4
        real(dp), intent(in) :: r8
        complex(dp), intent(in) :: z8
        real(sp), intent(in) :: r4
        complex(dp) :: res
        real(dp), parameter :: tol = 1.0e-12_dp

        res = z4 * r8
        if (abs(real(res, kind=dp) - 7.5_dp) > tol .or. abs(aimag(res) - (-10.0_dp)) > tol) error stop 41
        res = r8 * z4
        if (abs(real(res, kind=dp) - 7.5_dp) > tol .or. abs(aimag(res) - (-10.0_dp)) > tol) error stop 42
        res = z4 / r8
        if (abs(real(res, kind=dp) - 1.2_dp) > tol .or. abs(aimag(res) - (-1.6_dp)) > tol) error stop 43

        res = z8 * r4
        if (abs(real(res, kind=dp) - 7.5_dp) > tol .or. abs(aimag(res) - (-10.0_dp)) > tol) error stop 44
        res = r4 - z8
        if (abs(real(res, kind=dp) - (-0.5_dp)) > tol .or. abs(aimag(res) - 4.0_dp) > tol) error stop 45
        res = z8 / r4
        if (abs(real(res, kind=dp) - 1.2_dp) > tol .or. abs(aimag(res) - (-1.6_dp)) > tol) error stop 46
    end subroutine test_mixed_kinds

    subroutine test_array_scaling(n, s_mul, s_div)
        integer, intent(in) :: n
        real(dp), intent(in) :: s_mul, s_div
        complex(dp) :: f(n)
        integer :: i
        real(dp), parameter :: tol = 1.0e-12_dp

        do i = 1, n
            f(i) = cmplx(real(i, kind=dp), -2.0_dp * real(i, kind=dp), kind=dp)
        end do

        f(1:n) = f(1:n) * s_mul
        do i = 1, n
            if (abs(real(f(i), kind=dp) - 0.25_dp * real(i, kind=dp)) > tol .or. &
                abs(aimag(f(i)) - (-0.5_dp * real(i, kind=dp))) > tol) error stop 51
        end do

        f(1:n) = f(1:n) / s_div
        do i = 1, n
            if (abs(real(f(i), kind=dp) - 0.125_dp * real(i, kind=dp)) > tol .or. &
                abs(aimag(f(i)) - (-0.25_dp * real(i, kind=dp))) > tol) error stop 52
        end do

        f(1:n) = 1.0_dp - f(1:n)
        do i = 1, n
            if (abs(real(f(i), kind=dp) - (1.0_dp - 0.125_dp * real(i, kind=dp))) > tol .or. &
                abs(aimag(f(i)) - (0.25_dp * real(i, kind=dp))) > tol) error stop 53
        end do
    end subroutine test_array_scaling

end program complex_real_binop_01
