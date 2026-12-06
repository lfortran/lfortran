program intrinsics_fp_subnormal_01
    use iso_fortran_env, only: dp => real64, sp => real32, i64 => int64
    implicit none
    real(dp) :: sub_d, tiny_d, huge_d, zero_d
    real(sp) :: sub_s, tiny_s, zero_s
    integer(i64) :: k64

    sub_d = 2.0_dp**(-1074)
    tiny_d = tiny(1.0_dp)
    huge_d = huge(1.0_dp)
    zero_d = sub_d - sub_d
    sub_s = 2.0_sp**(-149)
    tiny_s = tiny(1.0_sp)
    zero_s = sub_s - sub_s

    ! Compile-time constant folding
    if (scale(2.0_dp**(-1074), 1074) /= 1.0_dp) error stop 1
    if (exponent(2.0_dp**(-1074)) /= -1073) error stop 2
    if (fraction(2.0_dp**(-1074)) /= 0.5_dp) error stop 3
    if (set_exponent(2.0_dp**(-1074), 1) /= 1.0_dp) error stop 4
    if (scale(2.0_sp**(-149), 149) /= 1.0_sp) error stop 5
    if (exponent(2.0_sp**(-149)) /= -148) error stop 6
    if (fraction(2.0_sp**(-149)) /= 0.5_sp) error stop 7
    if (set_exponent(2.0_sp**(-149), 1) /= 1.0_sp) error stop 8

    ! Runtime double precision
    if (scale(sub_d, 1074) /= 1.0_dp) error stop 11
    if (scale(sub_d, 2097) /= 2.0_dp**1023) error stop 12
    k64 = 1074_i64
    if (scale(sub_d, k64) /= 1.0_dp) error stop 13
    if (exponent(sub_d) /= -1073) error stop 14
    if (exponent(tiny_d) /= -1021) error stop 15
    if (exponent(zero_d) /= 0) error stop 16
    if (fraction(sub_d) /= 0.5_dp) error stop 17
    if (fraction(-sub_d) /= -0.5_dp) error stop 18
    if (fraction(zero_d) /= 0.0_dp) error stop 19
    if (set_exponent(sub_d, 1) /= 1.0_dp) error stop 20
    if (set_exponent(1.0_dp + zero_d, -1073) /= sub_d) error stop 21
    if (scale(huge_d, -2097) /= 2.0_dp**(-1073)) error stop 22

    ! Runtime single precision
    if (scale(sub_s, 149) /= 1.0_sp) error stop 31
    if (exponent(sub_s) /= -148) error stop 32
    if (exponent(tiny_s) /= -125) error stop 33
    if (exponent(zero_s) /= 0) error stop 34
    if (fraction(sub_s) /= 0.5_sp) error stop 35
    if (set_exponent(sub_s, 1) /= 1.0_sp) error stop 36
    if (set_exponent(1.0_sp + zero_s, -148) /= sub_s) error stop 37

    print *, "ok"
end program
