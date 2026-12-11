program integer_kind_16_01
    implicit none

    ! Compile-time selected_int_kind checks
    integer, parameter :: k18 = selected_int_kind(18)
    integer, parameter :: k19 = selected_int_kind(19)
    integer, parameter :: k38 = selected_int_kind(38)
    integer, parameter :: k39 = selected_int_kind(39)
    integer, parameter :: k19_16 = selected_int_kind(19_16)

    ! Compile-time inquiry intrinsics and large literals
    integer(16), parameter :: big_max = 170141183460469231731687303715884105727_16
    integer(16), parameter :: big_min = -huge(0_16) - 1_16
    integer(16), parameter :: p_huge = huge(0_16)
    integer, parameter :: p_range = range(0_16)
    integer, parameter :: p_digits = digits(0_16)
    integer, parameter :: p_bits = bit_size(0_16)
    integer, parameter :: p_storage = storage_size(0_16)
    integer, parameter :: p_kind = kind(0_16)

    ! Compile-time >64-bit literals and BOZ constants
    integer(16), parameter :: ten20 = 100000000000000000000_16
    integer(16), parameter :: ten30 = 1000000000000000000000000000000_16
    integer(16), parameter :: two100 = 1267650600228229401496703205376_16
    integer(16), parameter :: boz_pat = int(z'0123456789abcdef0123456789abcdef', 16)
    integer(16), parameter :: boz_max = int(z'7fffffffffffffffffffffffffffffff', 16)
    integer(16), parameter :: boz_min = int(z'80000000000000000000000000000000', 16)
    integer(16), parameter :: boz_neg1 = int(z'ffffffffffffffffffffffffffffffff', 16)
    integer(16), parameter :: boz_oct_max = int(o'1777777777777777777777777777777777777777777', 16)

    ! Compile-time arithmetic & bit folding
    integer(16), parameter :: c_add = ten20 + 23456789012345678901_16
    integer(16), parameter :: c_sub = ten20 - 30000000000000000000_16
    integer(16), parameter :: c_mul = 1000000000000000_16 * 1000000000000000_16
    integer(16), parameter :: c_div = ten30 / 10000000000_16
    integer(16), parameter :: c_pow = 2_16 ** 100
    integer(16), parameter :: c_mod = mod(-ten20 - 7_16, 10_16)
    integer(16), parameter :: c_modulo = modulo(-ten20 - 7_16, 10_16)
    integer(16), parameter :: c_abs = abs(-ten20)
    integer(16), parameter :: c_sign = sign(ten20, -1_16)
    integer(16), parameter :: c_dim = dim(ten20, c_sub)
    integer(16), parameter :: c_max = max(-ten20, ten20, c_sub)
    integer(16), parameter :: c_min = min(-ten20, ten20, c_sub)
    integer(16), parameter :: c_shl = shiftl(1_16, 100)
    integer(16), parameter :: c_shr = shiftr(two100, 100)
    integer(16), parameter :: c_sha = shifta(big_min, 127)
    integer(16), parameter :: c_ishft = ishft(1_16, 100)
    integer(16), parameter :: c_maskl64 = maskl(64, 16)
    integer(16), parameter :: c_maskr64 = maskr(64, 16)
    integer, parameter :: c_leadz = leadz(two100)
    integer, parameter :: c_trailz = trailz(two100)
    integer, parameter :: c_popcnt = popcnt(boz_pat)
    integer, parameter :: c_poppar = poppar(boz_pat)
    integer(16), parameter :: c_dshl = dshiftl(1_16, big_min, 1)
    integer(16), parameter :: c_dshr = dshiftr(1_16, 2_16, 1)
    integer(16), parameter :: c_ishftc = ishftc(1_16, -1, 128)
    logical, parameter :: c_bgt = bgt(big_min, big_max)
    logical, parameter :: c_blt = blt(big_max, big_min)
    logical, parameter :: c_bge = bge(big_min, big_min)
    logical, parameter :: c_ble = ble(0_16, big_max)
    integer(16), parameter :: c_nint = nint(2.0_8 ** 80, kind=16)
    integer(16), parameter :: c_floor = floor(-2.5_8, kind=16)
    integer(16), parameter :: c_ceiling = ceiling(2.5_8, kind=16)
    logical, parameter :: c_oor_max = out_of_range(2.0_8 ** 127, 0_16)
    logical, parameter :: c_oor_min = out_of_range(-2.0_8 ** 127, 0_16)
    logical, parameter :: c_oor_i8 = out_of_range(ten20, 0_8)
    logical, parameter :: c_oor_ok = out_of_range(100_16, 0_8)
    integer(16) :: k_idl
    integer(16), parameter :: p_arr(5) = [10_16, 20_16, 30_16, 40_16, 50_16]
    integer(16), parameter :: p_sec(3) = p_arr(2_16:4_16)
    integer(16), parameter :: p_idl(5) = [(k_idl, k_idl = 1_16, 5_16)]
    character(len=3), parameter :: c_rep = repeat("a", 3_16)
    character(len=1), parameter :: c_chr = char(65_16)
    character(len=1), parameter :: c_achr = achar(66_16)
    real(8), parameter :: c_scale = scale(1.0_8, 3_16)
    real(8), parameter :: c_setexp = set_exponent(1.0_8, 4_16)
    integer, parameter :: c_srk = selected_real_kind(15_16)
    integer, parameter :: c_slk = selected_logical_kind(8_16)
    character(len=10_16) :: s10
    character :: s10_star*(10_16)
    integer(16), parameter :: p_idl3(3) = [(k_idl, k_idl = 1_16, 3_16)]
    integer, parameter :: p_resh_ord(2, 3) = reshape([1, 2, 3, 4, 5, 6], [2_16, 3_16], order=[2_16, 1_16])
    integer(16), parameter :: p_dp_a(3) = [ten20, 2_16, -3_16]
    integer(16), parameter :: p_dp_b(3) = [4_16, ten20, 5_16]
    integer(16), parameter :: c_dot16 = dot_product(p_dp_a, p_dp_b)
    integer(16), parameter :: c_pack16(2) = pack([ten20, 2_16, -ten20], [.true., .false., .true.])
    integer, parameter :: p_b16(2_16:6_16) = [10, 20, 30, 40, 50]
    integer :: r_b16(1_16:5_16)
    integer(16) :: r_sp16(2, 2)
    integer :: r_sp(3, 2)
    integer :: r_resh_ord(2, 3)
    character(len=32) :: fmt_buf
    integer :: sc_res

    ! Compile-time kind=16 and integer(16) dim/kind arguments to inquiry/string/array intrinsics
    integer(16), parameter :: c_mixed_max = max(1, 2_16)
    integer(16), parameter :: c_mixed_min = min(1, 2_16)
    integer, parameter :: p_a1(2:6) = [1, 2, 3, 4, 5]
    integer, parameter :: p_a2(2, 3) = reshape([1, 2, 3, 4, 5, 6], [2_16, 3_16])
    logical, parameter :: p_m1(3) = [.true., .false., .true.]
    logical, parameter :: p_m2(2, 3) = reshape([.true., .false., .true., .true., .false., .false.], [2, 3])
    real(8), parameter :: p_r2(2, 2) = reshape([3.0_8, 4.0_8, 5.0_8, 12.0_8], [2, 2])
    integer(16), parameter :: c_lb16 = lbound(p_a1, 1, kind=16)
    integer(16), parameter :: c_ub16 = ubound(p_a1, 1, kind=16)
    integer(16), parameter :: c_sz16 = size(p_a1, kind=16)
    integer(16), parameter :: c_sh16(2) = shape(p_a2, kind=16)
    integer, parameter :: c_lb_d16 = lbound(p_a1, 1_16)
    integer, parameter :: c_ub_d16 = ubound(p_a1, 1_16)
    integer, parameter :: c_sz_d16 = size(p_a2, 2_16)
    integer, parameter :: c_sh_k4_16(2) = shape(p_a2, kind=4_16)
    integer(16), parameter :: c_len16 = len("abc", kind=16)
    integer(16), parameter :: c_lentrim16 = len_trim("ab  ", kind=16)
    integer, parameter :: c_lentrim4_16 = len_trim("ab  ", kind=4_16)
    integer(16), parameter :: c_ichar16 = ichar("A", kind=16)
    integer, parameter :: c_ichar4_16 = ichar("A", kind=4_16)
    integer(16), parameter :: c_iachar16 = iachar("A", kind=16)
    integer, parameter :: c_iachar4_16 = iachar("A", kind=4_16)
    integer(16), parameter :: c_idx16 = index("abcd", "bc", kind=16)
    integer, parameter :: c_idx4_16 = index("abcd", "bc", kind=4_16)
    integer(16), parameter :: c_ver16 = verify("ab", "a", kind=16)
    integer, parameter :: c_ver4_16 = verify("ab", "a", kind=4_16)
    integer(16), parameter :: c_scn16 = scan("ab", "b", kind=16)
    integer, parameter :: c_scn4_16 = scan("ab", "b", kind=4_16)
    integer(16), parameter :: c_cnt16 = count(p_m1, kind=16)
    integer, parameter :: c_cnt4_16 = count(p_m1, kind=4_16)
    integer, parameter :: c_cnt_d16(3) = count(p_m2, dim=1_16)
    integer(16), parameter :: c_cnt_d16_k16(3) = count(p_m2, dim=1_16, kind=16)
    integer, parameter :: c_sum_d16(3) = sum(p_a2, dim=1_16)
    logical, parameter :: c_par_d16(3) = parity(p_m2, dim=1_16)
    logical, parameter :: c_any_d16(3) = any(p_m2, dim=1_16)
    logical, parameter :: c_all_d16(3) = all(p_m2, dim=1_16)
    integer, parameter :: c_floc_d16 = findloc([10, 20, 30], 20, dim=1_16)

    ! Runtime variables
    integer(16) :: a, b, c, d, x, acc, base, k
    integer(16) :: arr(5), prod_arr(4)
    integer(16) :: mat_a(2, 2), mat_b(2, 2), mat_c(2, 2), v1(3), v2(3)
    integer :: r_a1(2:6), r_a2(2, 3)
    integer, allocatable :: r_alloc(:)
    logical :: r_m1(3), r_m2(2, 3)
    real(8) :: r_r2(2, 2)
    character(len=6) :: r_str
    integer(8) :: t_i8(2)
    integer(16) :: t_back
    integer(1) :: i1
    integer(2) :: i2
    integer(4) :: i4
    integer(8) :: i8
    real(4) :: r4
    real(8) :: r8
    real(16) :: r16
    complex(4) :: z4
    complex(8) :: z8
    logical :: flag
    integer :: r_arg, cnt

    ! 1. selected_int_kind (compile-time and runtime)
    if (k18 /= 8) error stop 1
    if (k19 /= 16) error stop 2
    if (k38 /= 16) error stop 3
    if (k39 /= -1) error stop 4
    if (k19_16 /= 16) error stop 5

    call check_sik(18, 8)
    call check_sik(19, 16)
    call check_sik(38, 16)
    call check_sik(39, -1)
    call check_sik_16(18_16, 8)
    call check_sik_16(19_16, 16)
    call check_sik_16(38_16, 16)
    call check_sik_16(39_16, -1)

    ! 2. Inquiry intrinsics and limits
    if (p_huge /= big_max) error stop 6
    if (big_min >= 0_16) error stop 7
    if (big_min + 1_16 /= -big_max) error stop 8
    if (p_range /= 38) error stop 9
    if (p_digits /= 127) error stop 10
    if (p_bits /= 128) error stop 11
    if (p_storage /= 128) error stop 12
    if (p_kind /= 16) error stop 13

    x = 0_16
    if (huge(x) /= big_max) error stop 14
    if (range(x) /= 38) error stop 15
    if (digits(x) /= 127) error stop 16
    if (bit_size(x) /= 128) error stop 17
    if (storage_size(x) /= 128) error stop 18
    if (kind(x) /= 16) error stop 19

    ! 3. BOZ constants > 64 bits
    if (boz_max /= big_max) error stop 20
    if (boz_min /= big_min) error stop 21
    if (boz_neg1 /= -1_16) error stop 22
    if (boz_oct_max /= big_max) error stop 23
    x = int(z'0123456789abcdef0123456789abcdef', 16)
    if (x /= boz_pat) error stop 24
    if (shiftr(boz_pat, 64) /= int(z'0123456789abcdef', 16)) error stop 25

    ! 4. Compile-time arithmetic checks
    if (c_add /= 123456789012345678901_16) error stop 26
    if (c_sub /= 70000000000000000000_16) error stop 27
    if (c_mul /= ten30) error stop 28
    if (c_div /= ten20) error stop 29
    if (c_pow /= two100) error stop 30
    if (c_mod /= -7_16) error stop 31
    if (c_modulo /= 3_16) error stop 32
    if (c_abs /= ten20) error stop 33
    if (c_sign /= -ten20) error stop 34
    if (c_dim /= 30000000000000000000_16) error stop 35
    if (c_max /= ten20) error stop 36
    if (c_min /= -ten20) error stop 37

    ! 5. Runtime arithmetic & comparisons
    a = make_i16(ten20)
    b = make_i16(30000000000000000000_16)
    if (a + b /= 130000000000000000000_16) error stop 38
    if (a - b /= 70000000000000000000_16) error stop 39
    if (-a /= -100000000000000000000_16) error stop 40
    if (-(-a) /= a) error stop 41

    c = make_i16(1000000000000000_16)
    if (c * c /= ten30) error stop 42
    if ((-c) * c /= -ten30) error stop 43
    d = make_i16(10000000000_16)
    if ((c * c) / d /= ten20) error stop 44
    if ((-ten30) / make_i16(3_16) /= -333333333333333333333333333333_16) error stop 45

    r_arg = 100
    if (make_i16(2_16) ** r_arg /= two100) error stop 46
    if (make_i16(2_16) ** make_i16(100_16) /= two100) error stop 47
    if (make_i16(-3_16) ** 5 /= -243_16) error stop 48
    if (make_i16(10_16) ** 30 /= ten30) error stop 49

    ! Comparisons: high-64 differ / low-64 equal, and vice versa
    c = shiftl(make_i16(1_16), 64) + 5_16
    d = shiftl(make_i16(2_16), 64) + 5_16
    if (.not. (c < d .and. c <= d .and. d > c .and. d >= c .and. c /= d)) error stop 50
    if (c > d .or. c >= d .or. c == d) error stop 51
    d = shiftl(make_i16(1_16), 64) + 6_16
    if (.not. (c < d .and. -d < -c)) error stop 52
    if (.not. (big_min < -ten30 .and. -ten30 < 0_16 .and. 0_16 < ten30 .and. ten30 < big_max)) error stop 53

    ! Runtime mod, modulo, abs, sign, dim, max, min
    a = make_i16(-ten20 - 7_16)
    b = make_i16(10_16)
    if (mod(a, b) /= -7_16) error stop 54
    if (modulo(a, b) /= 3_16) error stop 55
    if (mod(ten20 + 7_16, make_i16(-10_16)) /= 7_16) error stop 56
    if (modulo(ten20 + 7_16, make_i16(-10_16)) /= -3_16) error stop 57
    if (abs(a) /= ten20 + 7_16) error stop 58
    if (sign(make_i16(ten20), make_i16(-5_16)) /= -ten20) error stop 59
    if (sign(make_i16(-ten20), make_i16(5_16)) /= ten20) error stop 60
    if (dim(make_i16(ten20), make_i16(c_sub)) /= 30000000000000000000_16) error stop 61
    if (dim(make_i16(c_sub), make_i16(ten20)) /= 0_16) error stop 62
    if (max(make_i16(-ten20), make_i16(ten20), make_i16(c_sub)) /= ten20) error stop 63
    if (min(make_i16(-ten20), make_i16(ten20), make_i16(c_sub)) /= -ten20) error stop 64

    ! 6. Bit intrinsics (compile-time and runtime)
    if (c_shl /= two100) error stop 65
    if (c_shr /= 1_16) error stop 66
    if (c_sha /= -1_16) error stop 67
    if (c_ishft /= two100) error stop 68
    if (c_leadz /= 27) error stop 69
    if (c_trailz /= 100) error stop 70
    if (c_popcnt /= 64) error stop 71
    if (c_poppar /= 0) error stop 72
    if (c_maskl64 /= int(z'ffffffffffffffff0000000000000000', 16)) error stop 73
    if (c_maskr64 /= int(z'0000000000000000ffffffffffffffff', 16)) error stop 74

    a = make_i16(boz_pat)
    b = make_i16(c_maskl64)
    if (iand(a, b) /= int(z'0123456789abcdef0000000000000000', 16)) error stop 75
    if (ior(iand(a, b), iand(a, not(b))) /= a) error stop 76
    if (ieor(a, a) /= 0_16) error stop 77
    if (not(make_i16(0_16)) /= -1_16) error stop 78
    if (not(make_i16(big_max)) /= big_min) error stop 79

    x = make_i16(1_16)
    if (ishft(x, 100) /= two100) error stop 80
    if (ishft(make_i16(two100), -100) /= 1_16) error stop 81
    if (ishft(x, 0) /= 1_16) error stop 82
    if (shiftl(x, 127) /= big_min) error stop 83
    if (shiftr(make_i16(big_min), 127) /= 1_16) error stop 84
    if (shifta(make_i16(big_min), 127) /= -1_16) error stop 85
    if (shifta(make_i16(big_min), 64) /= -shiftl(make_i16(1_16), 63)) error stop 86

    x = make_i16(0_16)
    x = ibset(x, 0)
    x = ibset(x, 63)
    x = ibset(x, 64)
    x = ibset(x, 127)
    if (.not. (btest(x, 0) .and. btest(x, 63) .and. btest(x, 64) .and. btest(x, 127))) error stop 87
    if (btest(x, 1) .or. btest(x, 62) .or. btest(x, 65) .or. btest(x, 126)) error stop 88
    if (ibits(x, 62, 4) /= 6_16) error stop 89
    x = ibclr(x, 63)
    x = ibclr(x, 127)
    if (btest(x, 63) .or. btest(x, 127)) error stop 90
    if (x /= shiftl(1_16, 64) + 1_16) error stop 91

    if (leadz(make_i16(0_16)) /= 128) error stop 92
    if (trailz(make_i16(0_16)) /= 128) error stop 93
    if (leadz(make_i16(big_min)) /= 0) error stop 94
    if (trailz(make_i16(big_min)) /= 127) error stop 95
    if (leadz(make_i16(two100)) /= 27) error stop 96
    if (trailz(make_i16(two100)) /= 100) error stop 97
    if (popcnt(make_i16(0_16)) /= 0) error stop 98
    if (popcnt(make_i16(-1_16)) /= 128) error stop 99
    if (popcnt(make_i16(boz_pat)) /= 64) error stop 100
    if (poppar(make_i16(boz_pat)) /= 0) error stop 101
    if (poppar(make_i16(two100)) /= 1) error stop 102

    r_arg = 0
    if (maskl(r_arg, 16) /= 0_16) error stop 103
    if (maskr(r_arg, 16) /= 0_16) error stop 104
    r_arg = 1
    if (maskl(r_arg, 16) /= big_min) error stop 105
    if (maskr(r_arg, 16) /= 1_16) error stop 106
    r_arg = 64
    if (maskl(r_arg, 16) /= c_maskl64) error stop 107
    if (maskr(r_arg, 16) /= c_maskr64) error stop 108
    r_arg = 127
    if (maskl(r_arg, 16) /= -2_16) error stop 109
    if (maskr(r_arg, 16) /= big_max) error stop 110
    r_arg = 128
    if (maskl(r_arg, 16) /= -1_16) error stop 111
    if (maskr(r_arg, 16) /= -1_16) error stop 112

    ! 7. Conversions
    i1 = -42_1
    i2 = -12345_2
    i4 = -1234567890_4
    i8 = -9000000000000000000_8
    if (int(i1, 16) /= -42_16) error stop 113
    if (int(i2, 16) /= -12345_16) error stop 114
    if (int(i4, 16) /= -1234567890_16) error stop 115
    if (int(i8, 16) /= -9000000000000000000_16) error stop 116
    if (int(make_i16(-42_16), 1) /= i1) error stop 117
    if (int(make_i16(-12345_16), 2) /= i2) error stop 118
    if (int(make_i16(-1234567890_16), 4) /= i4) error stop 119
    if (int(make_i16(-9000000000000000000_16), 8) /= i8) error stop 120

    ! real(4/8/16) <-> integer(16)
    x = make_i16(shiftl(1_16, 20))
    r4 = real(x, 4)
    if (r4 /= 1048576.0_4) error stop 121
    if (int(r4, 16) /= x) error stop 122
    r4 = real(-x, 4)
    if (int(r4, 16) /= -x) error stop 123

    x = make_i16(shiftl(1_16, 80))
    r8 = real(x, 8)
    if (r8 /= 2.0_8 ** 80) error stop 124
    if (int(r8, 16) /= x) error stop 125
    r8 = real(-x, 8)
    if (int(r8, 16) /= -x) error stop 126

    x = make_i16(two100)
    r16 = real(x, 16)
    if (r16 /= 2.0_16 ** 100) error stop 127
    if (int(r16, 16) /= x) error stop 128
    r16 = real(-x, 16)
    if (int(r16, 16) /= -x) error stop 129

    ! complex(4/8) <-> integer(16)
    z4 = cmplx(make_i16(1024_16), make_i16(-2048_16), kind=4)
    if (int(z4, 16) /= 1024_16) error stop 130
    if (int(aimag(z4), 16) /= -2048_16) error stop 131
    z8 = cmplx(make_i16(shiftl(1_16, 80)), make_i16(-shiftl(1_16, 70)), kind=8)
    if (int(z8, 16) /= shiftl(1_16, 80)) error stop 132
    if (int(aimag(z8), 16) /= -shiftl(1_16, 70)) error stop 133

    ! logical <-> integer(16) via standard Fortran operations
    flag = (make_i16(ten20) /= 0_16)
    if (.not. flag) error stop 134
    if (merge(ten20, -ten20, flag) /= ten20) error stop 135
    flag = (make_i16(0_16) /= 0_16)
    if (flag) error stop 136
    if (merge(ten20, -ten20, flag) /= -ten20) error stop 137

    ! 8. Control flow: DO loops (unit, positive non-unit, negative step)
    base = make_i16(ten20)
    acc = 0_16
    cnt = 0
    do k = base, base + 9_16
        acc = acc + (k - base)
        cnt = cnt + 1
    end do
    if (cnt /= 10 .or. acc /= 45_16) error stop 138

    acc = 0_16
    cnt = 0
    do k = base, base + 20_16, 5_16
        acc = acc + (k - base)
        cnt = cnt + 1
    end do
    if (cnt /= 5 .or. acc /= 50_16) error stop 139

    acc = 0_16
    cnt = 0
    do k = base + 10_16, base, -2_16
        acc = acc + (k - base)
        cnt = cnt + 1
    end do
    if (cnt /= 6 .or. acc /= 30_16) error stop 140

    ! 9. SELECT CASE with >64-bit integer(16)
    if (classify_i16(make_i16(-ten20)) /= 1) error stop 141
    if (classify_i16(make_i16(ten20)) /= 2) error stop 142
    if (classify_i16(make_i16(ten20 + 5_16)) /= 3) error stop 143
    if (classify_i16(make_i16(ten30)) /= 4) error stop 144

    ! 10. Arrays: sum, product, maxval, minval
    arr = [ten20, -ten20, 2_16 * ten20, 5_16 * ten20, -3_16 * ten20]
    if (sum(arr) /= 4_16 * ten20) error stop 145
    if (maxval(arr) /= 5_16 * ten20) error stop 146
    if (minval(arr) /= -3_16 * ten20) error stop 147

    prod_arr = [1000000_16, 1000000_16, 1000000_16, 1000000_16]
    if (product(prod_arr) /= 1000000000000000000000000_16) error stop 148

    ! 11. dshiftl, dshiftr, ishftc, bgt/blt/bge/ble (compile-time and runtime)
    if (c_dshl /= 3_16) error stop 149
    if (c_dshr /= big_min + 1_16) error stop 150
    if (c_ishftc /= big_min) error stop 151
    if (.not. c_bgt) error stop 152
    if (.not. c_blt) error stop 153
    if (.not. c_bge) error stop 154
    if (.not. c_ble) error stop 155

    if (dshiftl(make_i16(1_16), make_i16(big_min), 1) /= 3_16) error stop 156
    if (dshiftr(make_i16(1_16), make_i16(2_16), 1) /= big_min + 1_16) error stop 157
    if (ishftc(make_i16(1_16), -1, 128) /= big_min) error stop 158
    if (ishftc(make_i16(big_min), 1, 128) /= 1_16) error stop 159
    if (.not. bgt(make_i16(big_min), make_i16(big_max))) error stop 160
    if (bgt(make_i16(big_max), make_i16(big_min))) error stop 161
    if (.not. blt(make_i16(big_max), make_i16(big_min))) error stop 162
    if (.not. bge(make_i16(big_min), make_i16(big_min))) error stop 163
    if (.not. ble(make_i16(0_16), make_i16(big_max))) error stop 164

    ! 12. nint, floor, ceiling with kind=16 (compile-time and runtime)
    if (c_nint /= shiftl(1_16, 80)) error stop 165
    if (c_floor /= -3_16) error stop 166
    if (c_ceiling /= 3_16) error stop 167
    r8 = make_r8(2.0_8 ** 80)
    if (nint(r8, kind=16) /= shiftl(1_16, 80)) error stop 168
    r8 = make_r8(-2.5_8)
    if (floor(r8, kind=16) /= -3_16) error stop 169
    r8 = make_r8(2.5_8)
    if (ceiling(r8, kind=16) /= 3_16) error stop 170

    ! 13. out_of_range (compile-time real->i16 and compile-time/runtime i16->i8)
    if (.not. c_oor_max) error stop 171
    if (c_oor_min) error stop 172
    if (.not. c_oor_i8) error stop 173
    if (c_oor_ok) error stop 174
    if (.not. out_of_range(make_i16(ten20), 0_8)) error stop 180
    if (out_of_range(make_i16(100_16), 0_8)) error stop 181

    ! 14. matmul, dot_product, transfer
    mat_a = reshape([ten20, 2_16, 3_16, 4_16], [2, 2])
    mat_b = reshape([5_16, 6_16, 7_16, 8_16], [2, 2])
    mat_c = matmul(mat_a, mat_b)
    if (mat_c(1, 1) /= 5_16 * ten20 + 18_16) error stop 182
    if (mat_c(2, 1) /= 34_16) error stop 183
    if (mat_c(1, 2) /= 7_16 * ten20 + 24_16) error stop 184
    if (mat_c(2, 2) /= 46_16) error stop 185

    v1 = [ten20, 2_16, -3_16]
    v2 = [4_16, ten20, 5_16]
    if (dot_product(v1, v2) /= 6_16 * ten20 - 15_16) error stop 186

    t_i8 = transfer(make_i16(boz_pat), t_i8)
    t_back = transfer(t_i8, 0_16)
    if (t_back /= boz_pat) error stop 187

    ! 15. integer(16) constant arguments to intrinsics, char len, implied-do, parameter section
    if (c_rep /= "aaa") error stop 188
    if (c_chr /= "A") error stop 189
    if (c_achr /= "B") error stop 190
    if (c_scale /= 8.0_8) error stop 191
    if (c_setexp /= 8.0_8) error stop 192
    if (c_srk /= 8) error stop 193
    if (c_slk /= 1) error stop 194
    if (len(s10) /= 10) error stop 195
    if (any(p_sec /= [20_16, 30_16, 40_16])) error stop 196
    if (any(p_idl /= [1_16, 2_16, 3_16, 4_16, 5_16])) error stop 197
    if (abs(bessel_jn(2_16, 1.0_8) - bessel_jn(2, 1.0_8)) > 1.0e-12_8) error stop 198
    if (abs(bessel_yn(2_16, 1.0_8) - bessel_yn(2, 1.0_8)) > 1.0e-12_8) error stop 199

    ! 16. Mixed-kind max/min, kind=16 inquiry/string/array intrinsics, integer(16) dim/kind args
    if (c_mixed_max /= 2_16 .or. kind(c_mixed_max) /= 16) error stop 202
    if (c_mixed_min /= 1_16 .or. kind(c_mixed_min) /= 16) error stop 203
    if (max(1, make_i16(2_16)) /= 2_16) error stop 204
    if (min(1, make_i16(2_16)) /= 1_16) error stop 205
    if (max(make_i16(ten20), 5) /= ten20) error stop 206
    if (min(make_i16(ten20), 5) /= 5_16) error stop 207

    if (c_lb16 /= 2_16 .or. kind(c_lb16) /= 16) error stop 208
    if (c_ub16 /= 6_16 .or. kind(c_ub16) /= 16) error stop 209
    if (c_sz16 /= 5_16 .or. kind(c_sz16) /= 16) error stop 210
    if (any(c_sh16 /= [2_16, 3_16]) .or. kind(c_sh16) /= 16) error stop 211
    if (c_lb_d16 /= 2) error stop 212
    if (c_ub_d16 /= 6) error stop 213
    if (c_sz_d16 /= 3) error stop 214
    if (any(c_sh_k4_16 /= [2, 3]) .or. kind(c_sh_k4_16) /= 4) error stop 215

    r_a1 = [1, 2, 3, 4, 5]
    r_a2 = p_a2
    allocate(r_alloc(3:7))
    r_alloc = [10, 20, 30, 40, 50]
    if (any(lbound(r_a1, kind=16) /= [2_16])) error stop 216
    if (any(ubound(r_a1, kind=16) /= [6_16])) error stop 217
    if (lbound(r_a1, 1, kind=16) /= 2_16) error stop 218
    if (ubound(r_a1, 1, kind=16) /= 6_16) error stop 219
    if (lbound(r_a1, 1_16) /= 2) error stop 220
    if (ubound(r_a1, 1_16) /= 6) error stop 221
    if (lbound(r_alloc, 1_16, kind=16) /= 3_16) error stop 222
    if (ubound(r_alloc, 1_16, kind=16) /= 7_16) error stop 223
    if (size(r_a1, kind=16) /= 5_16) error stop 224
    if (size(r_a1(3:5), kind=16) /= 3_16) error stop 225
    if (size(r_a2, 1_16) /= 2) error stop 226
    if (size(r_alloc, 1_16, kind=16) /= 5_16) error stop 227
    if (any(shape(r_a2, kind=16) /= [2_16, 3_16])) error stop 228
    if (any(shape(r_a2, kind=4_16) /= [2, 3])) error stop 229
    deallocate(r_alloc)

    if (c_len16 /= 3_16 .or. kind(c_len16) /= 16) error stop 230
    if (c_lentrim16 /= 2_16 .or. kind(c_lentrim16) /= 16) error stop 231
    if (c_lentrim4_16 /= 2 .or. kind(c_lentrim4_16) /= 4) error stop 232
    if (c_ichar16 /= 65_16 .or. kind(c_ichar16) /= 16) error stop 233
    if (c_ichar4_16 /= 65 .or. kind(c_ichar4_16) /= 4) error stop 234
    if (c_iachar16 /= 65_16 .or. kind(c_iachar16) /= 16) error stop 235
    if (c_iachar4_16 /= 65 .or. kind(c_iachar4_16) /= 4) error stop 236
    if (c_idx16 /= 2_16 .or. kind(c_idx16) /= 16) error stop 237
    if (c_idx4_16 /= 2 .or. kind(c_idx4_16) /= 4) error stop 238
    if (c_ver16 /= 2_16 .or. kind(c_ver16) /= 16) error stop 239
    if (c_ver4_16 /= 2 .or. kind(c_ver4_16) /= 4) error stop 240
    if (c_scn16 /= 2_16 .or. kind(c_scn16) /= 16) error stop 241
    if (c_scn4_16 /= 2 .or. kind(c_scn4_16) /= 4) error stop 242

    r_str = "abcd  "
    if (len(r_str, kind=16) /= 6_16) error stop 243
    if (len(trim(r_str), kind=16) /= 4_16) error stop 244
    if (len_trim(r_str, kind=16) /= 4_16) error stop 245
    if (len_trim(r_str, kind=4_16) /= 4) error stop 246
    if (ichar(r_str(1:1), kind=16) /= 97_16) error stop 247
    if (iachar(r_str(1:1), kind=16) /= 97_16) error stop 248
    if (index(r_str, "bc", kind=16) /= 2_16) error stop 249
    if (index(r_str, "bc", kind=4_16) /= 2) error stop 250
    if (verify(r_str, "ab", kind=16) /= 3_16) error stop 251
    if (scan(r_str, "cd", kind=16) /= 3_16) error stop 252

    if (c_cnt16 /= 2_16 .or. kind(c_cnt16) /= 16) error stop 253
    if (c_cnt4_16 /= 2 .or. kind(c_cnt4_16) /= 4) error stop 254
    if (any(c_cnt_d16 /= [1, 2, 0])) error stop 255
    if (any(c_cnt_d16_k16 /= [1_16, 2_16, 0_16]) .or. kind(c_cnt_d16_k16) /= 16) error stop 256
    if (any(c_sum_d16 /= [3, 7, 11])) error stop 257
    if (any(c_par_d16 .neqv. [.true., .false., .false.])) error stop 258
    if (any(c_any_d16 .neqv. [.true., .true., .false.])) error stop 259
    if (any(c_all_d16 .neqv. [.false., .true., .false.])) error stop 260
    if (c_floc_d16 /= 2) error stop 261

    r_m1 = p_m1
    r_m2 = p_m2
    r_r2 = p_r2
    if (count(r_m1, kind=16) /= 2_16) error stop 262
    if (count(r_m1, kind=4_16) /= 2) error stop 263
    if (any(count(r_m2, dim=1_16) /= [1, 2, 0])) error stop 264
    if (any(count(r_m2, dim=1_16, kind=16) /= [1_16, 2_16, 0_16])) error stop 265
    if (any(sum(r_a2, dim=1_16) /= [3, 7, 11])) error stop 266
    if (any(parity(r_m2, dim=1_16) .neqv. [.true., .false., .false.])) error stop 267
    if (any(any(r_m2, dim=1_16) .neqv. [.true., .true., .false.])) error stop 268
    if (any(all(r_m2, dim=1_16) .neqv. [.false., .true., .false.])) error stop 269
    if (any(abs(norm2(r_r2, dim=1_16) - [5.0_8, 13.0_8]) > 1.0e-12_8)) error stop 270
    if (findloc(r_a1, 4, dim=1_16) /= 4) error stop 271

    ! 17. Round-3 audit coverage: implied-do, spread, select case (--fast), slicing, reshape(order=), char len, dot_product/pack
    if (any(p_idl3 /= [1_16, 2_16, 3_16])) error stop 272
    if (any([(k_idl, k_idl = 1_16, 3_16)] /= [1_16, 2_16, 3_16])) error stop 273

    r_sp16 = spread([1_16, 2_16], 1_16, 2_16)
    if (any(shape(r_sp16) /= [2, 2])) error stop 274
    if (r_sp16(1, 1) /= 1_16 .or. r_sp16(2, 1) /= 1_16 .or. &
        r_sp16(1, 2) /= 2_16 .or. r_sp16(2, 2) /= 2_16) error stop 275
    r_sp = spread([1, 2], 1_16, 3_16)
    if (any(shape(r_sp) /= [3, 2]) .or. any(r_sp(:, 1) /= 1) .or. any(r_sp(:, 2) /= 2)) error stop 276

    ! Constant select case with open/closed ranges and >64-bit precision (dead_code_removal under --fast)
    sc_res = 0
    select case (10_16)
    case (:5_16)
        error stop 277
    case (6_16:15_16)
        sc_res = 1
    case default
        error stop 278
    end select
    if (sc_res /= 1) error stop 279

    sc_res = 0
    select case (ten20 + 1_16)
    case (:ten20)
        error stop 280
    case (ten20 + 1_16 : ten20 + 2_16)
        sc_res = 2
    case default
        error stop 281
    end select
    if (sc_res /= 2) error stop 282

    sc_res = 0
    select case (ten20 + 1_16)
    case (ten20)
        error stop 283
    case (ten20 + 1_16)
        sc_res = 3
    case default
        error stop 284
    end select
    if (sc_res /= 3) error stop 285

    ! Substring and array slicing with integer(16) indices, plus formatted write of kind-16 bounded array
    s10 = "abcdefghij"
    if (s10(1_16:3_16) /= "abc") error stop 286
    if (len(s10_star) /= 10) error stop 287
    if (p_b16(3_16) /= 20) error stop 288
    r_b16 = [1, 2, 3, 4, 5]
    if (any(r_b16(1_16:5_16) /= [1, 2, 3, 4, 5])) error stop 289
    if (any(r_b16(2_16:4_16) /= [2, 3, 4])) error stop 290
    write(fmt_buf, "(5I3)") r_b16(1_16:5_16)
    if (trim(fmt_buf) /= "  1  2  3  4  5") error stop 291
    write(fmt_buf, "(5I3)") r_b16
    if (trim(fmt_buf) /= "  1  2  3  4  5") error stop 292

    ! reshape with integer(16) shape and order
    if (any(p_resh_ord(:, 1) /= [1, 4]) .or. any(p_resh_ord(:, 2) /= [2, 5]) .or. &
        any(p_resh_ord(:, 3) /= [3, 6])) error stop 293
    r_resh_ord = reshape([1, 2, 3, 4, 5, 6], [2_16, 3_16], order=[2_16, 1_16])
    if (any(r_resh_ord /= p_resh_ord)) error stop 294

    ! Compile-time dot_product and pack on integer(16) parameter arrays
    if (c_dot16 /= 6_16 * ten20 - 15_16) error stop 295
    if (any(c_pack16 /= [ten20, -ten20])) error stop 296

    print *, "ok"

contains

    integer(16) function make_i16(v)
        integer(16), intent(in) :: v
        make_i16 = v
    end function

    real(8) function make_r8(v)
        real(8), intent(in) :: v
        make_r8 = v
    end function

    subroutine check_sik(r, expected)
        integer, intent(in) :: r, expected
        if (selected_int_kind(r) /= expected) error stop 200
    end subroutine

    subroutine check_sik_16(r, expected)
        integer(16), intent(in) :: r
        integer, intent(in) :: expected
        if (selected_int_kind(r) /= expected) error stop 201
    end subroutine

    integer function classify_i16(v)
        integer(16), intent(in) :: v
        select case (v)
        case (-100000000000000000000_16)
            classify_i16 = 1
        case (100000000000000000000_16)
            classify_i16 = 2
        case (100000000000000000001_16 : 100000000000000000010_16)
            classify_i16 = 3
        case default
            classify_i16 = 4
        end select
    end function

end program integer_kind_16_01
