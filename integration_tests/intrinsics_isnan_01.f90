program intrinsics_isnan_01
    use, intrinsic :: ieee_arithmetic, only: ieee_is_nan, ieee_value, &
        ieee_quiet_nan, ieee_signaling_nan, ieee_positive_inf, ieee_negative_inf
    implicit none

    integer, parameter :: sp = kind(1.0)
    integer, parameter :: dp = kind(1.0d0)

    real(sp) :: s_qnan, s_snan, s_pinf, s_ninf, s_zero, s_nzero, s_norm, s_neg
    real(dp) :: d_qnan, d_snan, d_pinf, d_ninf, d_zero, d_nzero, d_norm, d_neg
    real(sp) :: s_arr(5)
    real(dp) :: d_arr(5)
    logical :: mask(5)

    s_zero = 0.0_sp
    s_nzero = -0.0_sp
    s_norm = 3.25_sp
    s_neg = -1.0_sp
    s_pinf = ieee_value(0.0_sp, ieee_positive_inf)
    s_ninf = ieee_value(0.0_sp, ieee_negative_inf)
    s_qnan = ieee_value(0.0_sp, ieee_quiet_nan)
    s_snan = ieee_value(0.0_sp, ieee_signaling_nan)

    d_zero = 0.0_dp
    d_nzero = -0.0_dp
    d_norm = -42.5_dp
    d_neg = -1.0_dp
    d_pinf = ieee_value(0.0_dp, ieee_positive_inf)
    d_ninf = ieee_value(0.0_dp, ieee_negative_inf)
    d_qnan = ieee_value(0.0_dp, ieee_quiet_nan)
    d_snan = ieee_value(0.0_dp, ieee_signaling_nan)

    ! Scalar real(4): isnan
    if (.not. isnan(s_qnan)) error stop 1
    if (.not. isnan(s_snan)) error stop 2
    if (isnan(s_pinf)) error stop 3
    if (isnan(s_ninf)) error stop 4
    if (isnan(s_zero)) error stop 5
    if (isnan(s_nzero)) error stop 6
    if (isnan(s_norm)) error stop 7

    ! Scalar real(4): ieee_is_nan
    if (.not. ieee_is_nan(s_qnan)) error stop 8
    if (.not. ieee_is_nan(s_snan)) error stop 9
    if (ieee_is_nan(s_pinf)) error stop 10
    if (ieee_is_nan(s_ninf)) error stop 11
    if (ieee_is_nan(s_zero)) error stop 12
    if (ieee_is_nan(s_nzero)) error stop 13
    if (ieee_is_nan(s_norm)) error stop 14

    ! Scalar real(8): isnan
    if (.not. isnan(d_qnan)) error stop 15
    if (.not. isnan(d_snan)) error stop 16
    if (isnan(d_pinf)) error stop 17
    if (isnan(d_ninf)) error stop 18
    if (isnan(d_zero)) error stop 19
    if (isnan(d_nzero)) error stop 20
    if (isnan(d_norm)) error stop 21

    ! Scalar real(8): ieee_is_nan
    if (.not. ieee_is_nan(d_qnan)) error stop 22
    if (.not. ieee_is_nan(d_snan)) error stop 23
    if (ieee_is_nan(d_pinf)) error stop 24
    if (ieee_is_nan(d_ninf)) error stop 25
    if (ieee_is_nan(d_zero)) error stop 26
    if (ieee_is_nan(d_nzero)) error stop 27
    if (ieee_is_nan(d_norm)) error stop 28

    ! Array elemental calls: real(4)
    s_arr = [s_norm, s_qnan, s_pinf, s_snan, s_zero]
    mask = isnan(s_arr)
    if (.not. all(mask .eqv. [.false., .true., .false., .true., .false.])) error stop 29
    mask = ieee_is_nan(s_arr)
    if (.not. all(mask .eqv. [.false., .true., .false., .true., .false.])) error stop 30

    ! Array elemental calls: real(8)
    d_arr = [d_ninf, d_snan, d_zero, d_norm, d_qnan]
    mask = isnan(d_arr)
    if (.not. all(mask .eqv. [.false., .true., .false., .false., .true.])) error stop 31
    mask = ieee_is_nan(d_arr)
    if (.not. all(mask .eqv. [.false., .true., .false., .false., .true.])) error stop 32

    ! NaN produced by fast-math-eligible operations (e.g. sqrt of negative)
    if (.not. isnan(sqrt(s_neg))) error stop 33
    if (.not. ieee_is_nan(sqrt(s_neg))) error stop 34
    if (.not. isnan(sqrt(d_neg))) error stop 35
    if (.not. ieee_is_nan(sqrt(d_neg))) error stop 36

    print *, "ok"

end program intrinsics_isnan_01
