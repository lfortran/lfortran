program out_of_range_01
    use, intrinsic :: ieee_arithmetic, only: ieee_value, ieee_quiet_nan, &
        ieee_positive_inf, ieee_negative_inf
    implicit none

    ! Compile-time (parameter) checks
    ! int8 boundaries
    logical, parameter :: ct_i1_t1 = out_of_range(127.5_4, 1_1)
    logical, parameter :: ct_i1_r1 = out_of_range(127.5_4, 1_1, .true.)
    logical, parameter :: ct_i1_t2 = out_of_range(-128.5_4, 1_1, .false.)
    logical, parameter :: ct_i1_r2 = out_of_range(-128.5_4, 1_1, .true.)
    logical, parameter :: ct_i1_t3 = out_of_range(128.0_4, 1_1)
    logical, parameter :: ct_i1_t4 = out_of_range(-129.0_4, 1_1)

    ! int16 boundaries
    logical, parameter :: ct_i2_t1 = out_of_range(32767.5_4, 1_2)
    logical, parameter :: ct_i2_r1 = out_of_range(32767.5_4, 1_2, .true.)
    logical, parameter :: ct_i2_t2 = out_of_range(-32768.5_4, 1_2, .false.)
    logical, parameter :: ct_i2_r2 = out_of_range(-32768.5_4, 1_2, .true.)

    ! int32 boundaries with real64
    logical, parameter :: ct_i4_t1 = out_of_range(2147483647.5_8, 1_4)
    logical, parameter :: ct_i4_r1 = out_of_range(2147483647.5_8, 1_4, .true.)
    logical, parameter :: ct_i4_f1 = out_of_range(2147483647.5_8, 1_4, .false.)
    logical, parameter :: ct_i4_t2 = out_of_range(-2147483648.5_8, 1_4)
    logical, parameter :: ct_i4_r2 = out_of_range(-2147483648.5_8, 1_4, .true.)
    logical, parameter :: ct_i4_t3 = out_of_range(2147483648.0_8, 1_4)
    logical, parameter :: ct_i4_t4 = out_of_range(-2147483649.0_8, 1_4)

    ! int64 boundaries with real64
    logical, parameter :: ct_i8_hi = out_of_range(2.0_8**63, 1_8)
    logical, parameter :: ct_i8_lo = out_of_range(-2.0_8**63, 1_8)
    logical, parameter :: ct_i8_min_int = out_of_range(-huge(1_8) - 1_8, 1_8)

    ! Compile-time array folding
    real(8), parameter :: ct_arr(4) = [2147483647.5_8, -2147483648.5_8, 2147483648.0_8, -2147483649.0_8]
    logical, parameter :: ct_arr_t(4) = out_of_range(ct_arr, 1_4)
    logical, parameter :: ct_arr_r(4) = out_of_range(ct_arr, 1_4, .true.)

    ! Runtime variables
    real(4) :: r4, r4_nan, r4_pinf, r4_ninf
    real(8) :: r8, r8_nan, r8_pinf, r8_ninf
    real(8) :: rt_arr(6)
    logical :: res_arr(6)
    logical :: rnd_t, rnd_f
    integer(8) :: i8_min

    ! Verify compile-time results
    if (ct_i1_t1 .or. .not. ct_i1_r1) error stop 1
    if (ct_i1_t2 .or. .not. ct_i1_r2) error stop 2
    if (.not. ct_i1_t3 .or. .not. ct_i1_t4) error stop 3
    if (ct_i2_t1 .or. .not. ct_i2_r1) error stop 4
    if (ct_i2_t2 .or. .not. ct_i2_r2) error stop 5
    if (ct_i4_t1 .or. .not. ct_i4_r1 .or. ct_i4_f1) error stop 6
    if (ct_i4_t2 .or. .not. ct_i4_r2) error stop 7
    if (.not. ct_i4_t3 .or. .not. ct_i4_t4) error stop 8
    if (.not. ct_i8_hi .or. ct_i8_lo .or. ct_i8_min_int) error stop 9
    if (any(ct_arr_t .neqv. [.false., .false., .true., .true.])) error stop 10
    if (any(ct_arr_r .neqv. [.true., .true., .true., .true.])) error stop 11

    rnd_t = .true.
    rnd_f = .false.

    ! Runtime int8 boundaries (real32 and real64)
    r4 = make_r4(127.5_4)
    if (out_of_range(r4, 1_1)) error stop 12
    if (out_of_range(r4, 1_1, rnd_f)) error stop 13
    if (.not. out_of_range(r4, 1_1, rnd_t)) error stop 14
    r4 = make_r4(-128.5_4)
    if (out_of_range(r4, 1_1)) error stop 15
    if (.not. out_of_range(r4, 1_1, rnd_t)) error stop 16
    r4 = make_r4(128.0_4)
    if (.not. out_of_range(r4, 1_1)) error stop 17
    r4 = make_r4(-129.0_4)
    if (.not. out_of_range(r4, 1_1)) error stop 18

    ! Runtime int16 boundaries
    r8 = make_r8(32767.5_8)
    if (out_of_range(r8, 1_2)) error stop 19
    if (.not. out_of_range(r8, 1_2, rnd_t)) error stop 20
    r8 = make_r8(-32768.5_8)
    if (out_of_range(r8, 1_2)) error stop 21
    if (.not. out_of_range(r8, 1_2, rnd_t)) error stop 22
    r8 = make_r8(32768.0_8)
    if (.not. out_of_range(r8, 1_2)) error stop 23
    r8 = make_r8(-32769.0_8)
    if (.not. out_of_range(r8, 1_2)) error stop 24

    ! Runtime int32 boundaries with real64
    r8 = make_r8(2147483647.5_8)
    if (out_of_range(r8, 1_4)) error stop 25
    if (.not. out_of_range(r8, 1_4, .true.)) error stop 26
    if (out_of_range(r8, 1_4, .false.)) error stop 27
    if (.not. out_of_range(r8, 1_4, rnd_t)) error stop 28
    if (out_of_range(r8, 1_4, rnd_f)) error stop 29

    r8 = make_r8(-2147483648.5_8)
    if (out_of_range(r8, 1_4)) error stop 30
    if (.not. out_of_range(r8, 1_4, .true.)) error stop 31
    if (out_of_range(r8, 1_4, .false.)) error stop 32

    r8 = make_r8(2147483648.0_8)
    if (.not. out_of_range(r8, 1_4)) error stop 33
    r8 = make_r8(-2147483649.0_8)
    if (.not. out_of_range(r8, 1_4)) error stop 34
    r8 = make_r8(2147483647.25_8)
    if (out_of_range(r8, 1_4, .true.)) error stop 35
    r8 = make_r8(-2147483648.25_8)
    if (out_of_range(r8, 1_4, .true.)) error stop 36

    ! Runtime int32 boundaries with real32
    r4 = make_r4(2.0_4**31 + 256.0_4)
    if (.not. out_of_range(r4, 1_4)) error stop 37
    r4 = make_r4(-2.0_4**31)
    if (out_of_range(r4, 1_4)) error stop 39
    if (out_of_range(r4, 1_4, .true.)) error stop 40
    r4 = make_r4(2.0_4**31 - 128.0_4)
    if (out_of_range(r4, 1_4)) error stop 41
    r4 = make_r4(-2.0_4**31 - 256.0_4)
    if (.not. out_of_range(r4, 1_4)) error stop 42

    ! Runtime int64 boundaries with real64 and real32
    r8 = make_r8(2.0_8**63 + 2048.0_8)
    if (.not. out_of_range(r8, 1_8)) error stop 43
    r8 = make_r8(-2.0_8**63)
    if (out_of_range(r8, 1_8)) error stop 45
    if (out_of_range(r8, 1_8, .true.)) error stop 46
    r8 = make_r8(2.0_8**63 - 1024.0_8)
    if (out_of_range(r8, 1_8)) error stop 47
    r8 = make_r8(-2.0_8**63 - 2048.0_8)
    if (.not. out_of_range(r8, 1_8)) error stop 48

    ! Runtime int64 min integer value
    i8_min = -huge(1_8) - 1_8
    if (out_of_range(i8_min, 1_8)) error stop 51

    ! NaN and +-Inf with integer molds (must be .true.) and real molds (must be .false.)
    r4_nan = ieee_value(0.0_4, ieee_quiet_nan)
    r4_pinf = ieee_value(0.0_4, ieee_positive_inf)
    r4_ninf = ieee_value(0.0_4, ieee_negative_inf)
    r8_nan = ieee_value(0.0_8, ieee_quiet_nan)
    r8_pinf = ieee_value(0.0_8, ieee_positive_inf)
    r8_ninf = ieee_value(0.0_8, ieee_negative_inf)

    if (.not. out_of_range(r4_nan, 1_1)) error stop 52
    if (.not. out_of_range(r4_nan, 1_2)) error stop 53
    if (.not. out_of_range(r4_nan, 1_4)) error stop 54
    if (.not. out_of_range(r4_nan, 1_4, .true.)) error stop 55
    if (.not. out_of_range(r4_nan, 1_8)) error stop 56
    if (.not. out_of_range(r8_nan, 1_1)) error stop 57
    if (.not. out_of_range(r8_nan, 1_2)) error stop 58
    if (.not. out_of_range(r8_nan, 1_4)) error stop 59
    if (.not. out_of_range(r8_nan, 1_4, .true.)) error stop 60
    if (.not. out_of_range(r8_nan, 1_8)) error stop 61

    if (.not. out_of_range(r4_pinf, 1_1)) error stop 62
    if (.not. out_of_range(r4_ninf, 1_2)) error stop 63
    if (.not. out_of_range(r4_pinf, 1_4)) error stop 64
    if (.not. out_of_range(r4_ninf, 1_8)) error stop 65
    if (.not. out_of_range(r8_pinf, 1_4)) error stop 66
    if (.not. out_of_range(r8_ninf, 1_8)) error stop 67

    if (out_of_range(r4_nan, 1.0_4)) error stop 68
    if (out_of_range(r4_nan, 1.0_8)) error stop 69
    if (out_of_range(r8_nan, 1.0_4)) error stop 70
    if (out_of_range(r8_nan, 1.0_8)) error stop 71
    if (out_of_range(r4_pinf, 1.0_4)) error stop 72
    if (out_of_range(r4_ninf, 1.0_4)) error stop 73
    if (out_of_range(r8_pinf, 1.0_4)) error stop 74
    if (out_of_range(r8_ninf, 1.0_4)) error stop 75
    if (out_of_range(r8_pinf, 1.0_8)) error stop 76
    if (out_of_range(r8_ninf, 1.0_8)) error stop 77

    ! Finite real64 vs real32 mold
    r8 = make_r8(4.0e38_8)
    if (.not. out_of_range(r8, 1.0_4)) error stop 78
    r8 = make_r8(-4.0e38_8)
    if (.not. out_of_range(r8, 1.0_4)) error stop 79
    r8 = make_r8(real(huge(1.0_4), 8))
    if (out_of_range(r8, 1.0_4)) error stop 80
    r8 = make_r8(-real(huge(1.0_4), 8))
    if (out_of_range(r8, 1.0_4)) error stop 81

    ! Runtime elemental array calls
    rt_arr = [2147483647.5_8, -2147483648.5_8, 2147483648.0_8, -2147483649.0_8, r8_nan, r8_pinf]
    res_arr = out_of_range(rt_arr, 1_4)
    if (any(res_arr .neqv. [.false., .false., .true., .true., .true., .true.])) error stop 82
    res_arr = out_of_range(rt_arr, 1_4, .true.)
    if (any(res_arr .neqv. [.true., .true., .true., .true., .true., .true.])) error stop 83
    res_arr = out_of_range(rt_arr, 1.0_4)
    if (any(res_arr .neqv. [.false., .false., .false., .false., .false., .false.])) error stop 84

    print *, "ok"
contains
    real(4) function make_r4(v)
        real(4), intent(in) :: v
        make_r4 = v
    end function

    real(8) function make_r8(v)
        real(8), intent(in) :: v
        make_r8 = v
    end function
end program out_of_range_01
