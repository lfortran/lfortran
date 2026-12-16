program integer_kind_16_03
    use, intrinsic :: ieee_arithmetic, only: ieee_value, ieee_quiet_nan
    implicit none
    integer(16), parameter :: min_lit = -170141183460469231731687303715884105728_16
    integer(16) :: x
    real(4) :: r4
    real(8) :: r8
    real(16) :: r16
    character(len=64) :: buf

    if (min_lit /= -huge(0_16) - 1_16) error stop 1
    if (min_lit /= int(z'80000000000000000000000000000000', 16)) error stop 2
    x = -170141183460469231731687303715884105728_16
    if (x /= min_lit) error stop 3
    if (x + 1_16 /= -huge(0_16)) error stop 4
    write(buf, '(I0)') x
    if (trim(buf) /= '-170141183460469231731687303715884105728') error stop 5

    ! Runtime out_of_range(real, 0_16): 2^127, -2^127, NaN, in-range, out-of-range
    r8 = make_r8(2.0_8 ** 127)
    if (.not. out_of_range(r8, 0_16)) error stop 6
    r8 = make_r8(-2.0_8 ** 127)
    if (out_of_range(r8, 0_16)) error stop 7
    r8 = make_r8(-2.0_8 ** 126)
    if (out_of_range(r8, 0_16)) error stop 8
    r8 = make_r8(-2.0_8 ** 128)
    if (.not. out_of_range(r8, 0_16)) error stop 9
    r4 = make_r4(2.0_4 ** 127)
    if (.not. out_of_range(r4, 0_16)) error stop 10
    r4 = make_r4(-2.0_4 ** 127)
    if (out_of_range(r4, 0_16)) error stop 11
    r16 = make_r16(2.0_16 ** 127)
    if (.not. out_of_range(r16, 0_16)) error stop 12
    r16 = make_r16(-2.0_16 ** 127)
    if (out_of_range(r16, 0_16)) error stop 13
    r8 = make_r8(ieee_value(0.0_8, ieee_quiet_nan))
    if (.not. out_of_range(r8, 0_16)) error stop 14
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
    real(16) function make_r16(v)
        real(16), intent(in) :: v
        make_r16 = v
    end function
end program integer_kind_16_03
