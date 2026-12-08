program real10_ieee_value_01
    ! ieee_value and the sign and inquiry functions of ieee_arithmetic for
    ! real(10), whatever its storage on the target.
    use, intrinsic :: ieee_arithmetic
    implicit none
    integer, parameter :: xp = 10
    real(xp) :: x, pinf, ninf, qnan, snan, pzero, nzero, pden, nden, pnorm, nnorm
    real(xp) :: big, small

    x = 1.0_xp
    pinf = ieee_value(x, ieee_positive_inf)
    ninf = ieee_value(x, ieee_negative_inf)
    qnan = ieee_value(x, ieee_quiet_nan)
    snan = ieee_value(x, ieee_signaling_nan)
    pzero = ieee_value(x, ieee_positive_zero)
    nzero = ieee_value(x, ieee_negative_zero)
    pden = ieee_value(x, ieee_positive_denormal)
    nden = ieee_value(x, ieee_negative_denormal)
    pnorm = ieee_value(x, ieee_positive_normal)
    nnorm = ieee_value(x, ieee_negative_normal)

    if (.not. (pinf > huge(x))) error stop
    if (.not. (ninf < -huge(x))) error stop
    if (.not. (pnorm >= tiny(x) .and. pnorm <= huge(x))) error stop
    if (.not. (nnorm <= -tiny(x) .and. nnorm >= -huge(x))) error stop
    if (pzero /= 0.0_xp .or. nzero /= 0.0_xp) error stop
    if (.not. (pden > 0.0_xp .and. pden < tiny(x))) error stop
    if (.not. (nden < 0.0_xp .and. nden > -tiny(x))) error stop

    if (.not. ieee_is_nan(qnan)) error stop
    if (.not. ieee_is_nan(snan)) error stop
    if (ieee_is_nan(pinf) .or. ieee_is_nan(ninf) .or. ieee_is_nan(x)) error stop

    if (ieee_is_finite(pinf) .or. ieee_is_finite(ninf)) error stop
    if (ieee_is_finite(qnan) .or. ieee_is_finite(snan)) error stop
    if (.not. (ieee_is_finite(x) .and. ieee_is_finite(pden))) error stop

    if (.not. (ieee_is_negative(ninf) .and. ieee_is_negative(nzero))) error stop
    if (.not. ieee_is_negative(nden)) error stop
    if (ieee_is_negative(pinf) .or. ieee_is_negative(pzero)) error stop
    if (ieee_is_negative(x)) error stop

    if (ieee_copy_sign(2.0_xp, -1.0_xp) /= -2.0_xp) error stop
    if (ieee_copy_sign(-2.0_xp, 1.0_xp) /= 2.0_xp) error stop
    if (ieee_copy_sign(1.0_xp, nzero) /= -1.0_xp) error stop
    if (.not. (ieee_copy_sign(pinf, -1.0_xp) < -huge(x))) error stop
    if (.not. ieee_is_negative(ieee_copy_sign(pzero, ninf))) error stop

    ! Normal values beyond the range of real(8), computed at run time
    big = 1.0e300_xp
    big = big * big
    small = 1.0e-300_xp
    small = small * small
    if (.not. (big > 1.0e300_xp .and. small > 0.0_xp)) error stop
    if (.not. (ieee_is_finite(big) .and. ieee_is_finite(-big))) error stop

    if (.not. ieee_support_datatype(x)) error stop
    if (.not. ieee_support_inf(x)) error stop
    if (.not. ieee_support_nan(x)) error stop
end program real10_ieee_value_01
