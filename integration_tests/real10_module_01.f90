program real10_module_01
    use, intrinsic :: ieee_arithmetic, only: ieee_is_negative, ieee_is_nan, &
        ieee_value, ieee_quiet_nan
    use real10_module_01_mod, only: r_zero, r_nzero, r_one, r_neg, r_pi, sentinel
    implicit none
    real(10) :: z, nz, q

    if (sentinel /= 42) error stop "sentinel"
    z = r_zero
    nz = r_nzero
    if (z /= 0.0_10 .or. ieee_is_negative(z)) error stop "r_zero"
    if (nz /= 0.0_10 .or. .not. ieee_is_negative(nz)) error stop "r_nzero"
    if (r_one /= 1.0_10) error stop "r_one"
    if (r_neg /= -2.5_10) error stop "r_neg"
    if (abs(r_pi - 3.141592653589793238_10) > 4.0_10 * epsilon(1.0_10)) error stop "r_pi"
    q = ieee_value(r_one, ieee_quiet_nan)
    if (.not. ieee_is_nan(q)) error stop "ieee_is_nan"
end program real10_module_01
