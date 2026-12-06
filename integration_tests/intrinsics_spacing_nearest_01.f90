program intrinsics_spacing_nearest_01
    use iso_fortran_env, only: dp => real64, sp => real32
    implicit none
    real(dp) :: sub_d, tiny_d, huge_d, zero_d, neg_one_d
    real(sp) :: sub_s, tiny_s, huge_s, zero_s, neg_one_s

    sub_d = 2.0_dp**(-1074)
    tiny_d = tiny(1.0_dp)
    huge_d = huge(1.0_dp)
    zero_d = sub_d - sub_d
    neg_one_d = -1.0_dp + zero_d

    sub_s = 2.0_sp**(-149)
    tiny_s = tiny(1.0_sp)
    huge_s = huge(1.0_sp)
    zero_s = sub_s - sub_s
    neg_one_s = -1.0_sp + zero_s

    ! Compile-time
    if (spacing(0.0_dp) /= tiny(1.0_dp)) error stop 1
    if (spacing(2.0_dp**(-1074)) /= tiny(1.0_dp)) error stop 2
    if (spacing(-1.0_dp) /= spacing(1.0_dp)) error stop 3
    if (spacing(huge(1.0_dp)) /= 2.0_dp**971) error stop 4
    if (spacing(0.0_sp) /= tiny(1.0_sp)) error stop 5
    if (spacing(2.0_sp**(-149)) /= tiny(1.0_sp)) error stop 6
    if (spacing(-1.0_sp) /= spacing(1.0_sp)) error stop 7
    if (spacing(huge(1.0_sp)) /= 2.0_sp**104) error stop 8

    ! Runtime double
    if (spacing(zero_d) /= tiny_d) error stop 11
    if (spacing(sub_d) /= tiny_d) error stop 12
    if (spacing(tiny_d) /= tiny_d) error stop 13
    if (spacing(neg_one_d) /= epsilon(1.0_dp)) error stop 14
    if (spacing(huge_d) /= 2.0_dp**971) error stop 15
    if (nearest(zero_d, -1.0_dp) /= -sub_d) error stop 16
    if (nearest(zero_d, 1.0_dp) /= sub_d) error stop 17

    ! Runtime single
    if (spacing(zero_s) /= tiny_s) error stop 21
    if (spacing(sub_s) /= tiny_s) error stop 22
    if (spacing(tiny_s) /= tiny_s) error stop 23
    if (spacing(neg_one_s) /= epsilon(1.0_sp)) error stop 24
    if (spacing(huge_s) /= 2.0_sp**104) error stop 25
    if (nearest(zero_s, -1.0_sp) /= -sub_s) error stop 26
    if (nearest(zero_s, 1.0_sp) /= sub_s) error stop 27

    print *, "ok"
end program
