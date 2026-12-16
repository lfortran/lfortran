program format_sp_g_01
    use iso_fortran_env, only: real32, real64
    use ieee_arithmetic, only: ieee_value, ieee_positive_inf, ieee_negative_inf
    implicit none
    character(len=64) :: buf
    real(real32) :: r32_pos, r32_zero, r32_nzero, r32_neg
    real(real64) :: r64_pos, r64_zero, r64_nzero, r64_neg, r64_big, r64_small
    real(real64) :: pos_inf, neg_inf

    r32_pos = 1.0_real32
    r32_zero = 0.0_real32
    r32_nzero = -0.0_real32
    r32_neg = -1.0_real32

    r64_pos = 1.0_real64
    r64_zero = 0.0_real64
    r64_nzero = -0.0_real64
    r64_neg = -1.0_real64
    r64_big = 1.25e10_real64
    r64_small = 1.25e-5_real64
    pos_inf = ieee_value(1.0_real64, ieee_positive_inf)
    neg_inf = ieee_value(1.0_real64, ieee_negative_inf)

    ! SP with Gw.d in F-mode (positive, zero, negative zero, negative)
    write(buf, '(SP,G14.7)') r32_zero
    if (trim(adjustl(buf)) /= '+0.000000') error stop 1
    write(buf, '(SP,G14.7)') r32_pos
    if (trim(adjustl(buf)) /= '+1.000000') error stop 2
    write(buf, '(SP,G14.7)') r32_nzero
    if (trim(adjustl(buf)) /= '-0.000000') error stop 3
    write(buf, '(SP,G14.7)') r32_neg
    if (trim(adjustl(buf)) /= '-1.000000') error stop 4

    write(buf, '(SP,G14.7)') r64_zero
    if (trim(adjustl(buf)) /= '+0.000000') error stop 5
    write(buf, '(SP,G14.7)') r64_pos
    if (trim(adjustl(buf)) /= '+1.000000') error stop 6
    write(buf, '(SP,G14.7)') r64_nzero
    if (trim(adjustl(buf)) /= '-0.000000') error stop 7
    write(buf, '(SP,G14.7)') r64_neg
    if (trim(adjustl(buf)) /= '-1.000000') error stop 8

    ! SP with Gw.d and Gw.dEe in E-mode and F-mode
    write(buf, '(SP,G14.7)') r64_big
    if (trim(adjustl(buf)) /= '+0.1250000E+11') error stop 9
    write(buf, '(SP,G14.7)') r64_small
    if (trim(adjustl(buf)) /= '+0.1250000E-04') error stop 10
    write(buf, '(SP,G14.4E3)') r64_big
    if (trim(adjustl(buf)) /= '+0.1250E+011') error stop 11
    write(buf, '(SP,G14.4E3)') r64_pos
    if (trim(adjustl(buf)) /= '+1.000') error stop 12

    ! Leading zero stripping in E-mode when '+' causes width overflow
    write(buf, '(SP,G10.4)') 0.1234e10_real64
    if (buf(1:10) /= '+.1234E+10') error stop 13
    write(buf, '(SP,G11.4)') 0.1234e10_real64
    if (buf(1:11) /= '+0.1234E+10') error stop 14

    ! SP with G0 and G0.d
    write(buf, '(SP,G0)') r32_pos
    if (buf(1:1) /= '+') error stop 15
    write(buf, '(SP,G0)') r64_zero
    if (buf(1:1) /= '+') error stop 16
    write(buf, '(SP,G0)') r64_neg
    if (buf(1:1) /= '-') error stop 17
    write(buf, '(SP,G0.4)') r64_pos
    if (trim(adjustl(buf)) /= '+1.000') error stop 18
    write(buf, '(SP,G0.4)') r64_big
    if (buf(1:1) /= '+') error stop 19

    ! SP with +/-Infinity
    write(buf, '(SP,G14.7)') pos_inf
    if (trim(adjustl(buf)) /= '+Infinity') error stop 20
    write(buf, '(SP,G6.2)') pos_inf
    if (trim(adjustl(buf)) /= '+Inf') error stop 21
    write(buf, '(SP,G14.7)') neg_inf
    if (trim(adjustl(buf)) /= '-Infinity') error stop 22

    ! Switching between SP, SS, and S in one format
    write(buf, '(SP,G10.3,SS,G10.3,S,G10.3)') 1.5_real64, 1.5_real64, 1.5_real64
    if (buf(1:30) /= ' +1.50      1.50      1.50    ') error stop 23

    ! Integers with SP, SS, S and G0 / Gw.d
    write(buf, '(SP,G0)') 42
    if (trim(buf) /= '+42') error stop 24
    write(buf, '(SP,G0)') 0
    if (trim(buf) /= '+0') error stop 25
    write(buf, '(SP,G0)') -42
    if (trim(buf) /= '-42') error stop 26
    write(buf, '(SP,G6.0)') 42
    if (buf(1:6) /= '   +42') error stop 27
    write(buf, '(SP,G6.0)') 0
    if (buf(1:6) /= '    +0') error stop 28
    write(buf, '(SP,G0,1X,SS,G0,1X,S,G0)') 7, 7, 7
    if (trim(buf) /= '+7 7 7') error stop 29

    print *, "OK"
end program format_sp_g_01
