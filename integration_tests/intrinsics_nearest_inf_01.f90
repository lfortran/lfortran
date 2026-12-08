program intrinsics_nearest_inf_01
    use, intrinsic :: ieee_arithmetic, only: ieee_value, ieee_positive_inf, &
        ieee_negative_inf, ieee_quiet_nan, ieee_is_finite, ieee_is_nan
    use, intrinsic :: iso_fortran_env, only: real128
    implicit none

    real(real128) :: pinf, ninf, qnan, r, h

    pinf = ieee_value(pinf, ieee_positive_inf)
    ninf = ieee_value(ninf, ieee_negative_inf)
    qnan = ieee_value(qnan, ieee_quiet_nan)
    h = huge(0.0_real128)

    ! +Inf toward -Inf -> +huge
    r = nearest(pinf, -1.0_real128)
    if (.not. ieee_is_finite(r)) error stop 1
    if (r /= h) error stop 2

    ! -Inf toward +Inf -> -huge
    r = nearest(ninf, 1.0_real128)
    if (.not. ieee_is_finite(r)) error stop 3
    if (r /= -h) error stop 4

    ! +Inf toward +Inf -> +Inf
    r = nearest(pinf, 1.0_real128)
    if (ieee_is_finite(r) .or. ieee_is_nan(r)) error stop 5
    if (r /= pinf) error stop 6

    ! -Inf toward -Inf -> -Inf
    r = nearest(ninf, -1.0_real128)
    if (ieee_is_finite(r) .or. ieee_is_nan(r)) error stop 7
    if (r /= ninf) error stop 8

    ! NaN stays NaN in either direction
    r = nearest(qnan, 1.0_real128)
    if (.not. ieee_is_nan(r)) error stop 9
    r = nearest(qnan, -1.0_real128)
    if (.not. ieee_is_nan(r)) error stop 10

    ! +/-huge away from zero -> +/-Inf
    r = nearest(h, 1.0_real128)
    if (r /= pinf) error stop 11
    r = nearest(-h, -1.0_real128)
    if (r /= ninf) error stop 12

    print *, "ok"
end program
