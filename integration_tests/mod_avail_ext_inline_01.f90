program mod_avail_ext_inline_01
    use iso_fortran_env, only: dp => real64
    use mod_avail_ext_inline_01_mod, only: a_coeff, b_coeff, arrhenius_rate, &
        uses_private_var, uses_private_fn
    implicit none

    real(dp) :: val, expected, total
    integer :: i

    a_coeff = 2.5_dp
    b_coeff = -1.2_dp

    total = 0.0_dp
    do i = 1, 10
        total = total + arrhenius_rate(real(i, dp))
    end do

    expected = 0.0_dp
    do i = 1, 10
        expected = expected + a_coeff * (exp(b_coeff / real(i, dp)) + 2.0_dp)
    end do
    if (abs(total - expected) > 1.0e-12_dp) error stop 1

    val = uses_private_var(5.0_dp)
    if (abs(val - 15.0_dp) > 1.0e-12_dp) error stop 2

    val = uses_private_fn(5.0_dp)
    if (abs(val - 11.0_dp) > 1.0e-12_dp) error stop 3

    print *, "ok"
end program mod_avail_ext_inline_01
