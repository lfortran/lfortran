module math_vec_loop_01_mod
    use iso_fortran_env, only: dp => real64, sp => real32
    implicit none
contains

    subroutine compute_dp(n, x, p, y_exp, y_log, y_sin, y_cos, y_pow)
        integer, intent(in) :: n
        real(dp), intent(in) :: x(n), p(n)
        real(dp), intent(out) :: y_exp(n), y_log(n), y_sin(n), y_cos(n), y_pow(n)
        integer :: i
        do i = 1, n
            y_exp(i) = exp(x(i))
            y_log(i) = log(y_exp(i))
            y_sin(i) = sin(x(i))
            y_cos(i) = cos(x(i))
            y_pow(i) = (x(i) + 1.5_dp) ** p(i)
        end do
    end subroutine

    subroutine compute_sp(n, x, p, y_exp, y_log, y_sin, y_cos, y_pow)
        integer, intent(in) :: n
        real(sp), intent(in) :: x(n), p(n)
        real(sp), intent(out) :: y_exp(n), y_log(n), y_sin(n), y_cos(n), y_pow(n)
        integer :: i
        do i = 1, n
            y_exp(i) = exp(x(i))
            y_log(i) = log(y_exp(i))
            y_sin(i) = sin(x(i))
            y_cos(i) = cos(x(i))
            y_pow(i) = (x(i) + 1.5_sp) ** p(i)
        end do
    end subroutine

end module

program math_vec_loop_01
    use iso_fortran_env, only: dp => real64, sp => real32
    use math_vec_loop_01_mod
    implicit none

    integer, parameter :: n = 128
    real(dp) :: xd(n), pd(n), ed(n), ld(n), sd(n), cd(n), wd(n)
    real(sp) :: xs(n), ps(n), es(n), ls(n), ss(n), cs(n), ws(n)
    real(dp) :: ref_d
    real(sp) :: ref_s
    integer :: i

    do i = 1, n
        xd(i) = 0.02_dp * real(i - 64, dp)
        pd(i) = 0.7_dp + 0.01_dp * real(mod(i, 17), dp)
        xs(i) = real(xd(i), sp)
        ps(i) = real(pd(i), sp)
    end do

    call compute_dp(n, xd, pd, ed, ld, sd, cd, wd)
    call compute_sp(n, xs, ps, es, ls, ss, cs, ws)

    do i = 1, n
        if (abs(ld(i) - xd(i)) > 1.0e-12_dp) error stop 1
        if (abs(sd(i)**2 + cd(i)**2 - 1.0_dp) > 1.0e-12_dp) error stop 2
        ref_d = exp(pd(i) * log(xd(i) + 1.5_dp))
        if (abs(wd(i) - ref_d) > 1.0e-11_dp * abs(ref_d)) error stop 3

        if (abs(ls(i) - xs(i)) > 1.0e-5_sp) error stop 4
        if (abs(ss(i)**2 + cs(i)**2 - 1.0_sp) > 1.0e-5_sp) error stop 5
        ref_s = exp(ps(i) * log(xs(i) + 1.5_sp))
        if (abs(ws(i) - ref_s) > 1.0e-4_sp * abs(ref_s)) error stop 6
    end do

    ! Spot-check known values at i = 64 (x = 0.0)
    if (abs(ed(64) - 1.0_dp) > 1.0e-12_dp) error stop 7
    if (abs(sd(64)) > 1.0e-12_dp) error stop 8
    if (abs(cd(64) - 1.0_dp) > 1.0e-12_dp) error stop 9
    if (abs(es(64) - 1.0_sp) > 1.0e-5_sp) error stop 10
    if (abs(ss(64)) > 1.0e-5_sp) error stop 11
    if (abs(cs(64) - 1.0_sp) > 1.0e-5_sp) error stop 12

    print *, "ok"
end program
