program real10_ieee_support_01
    ! The ieee_support_* inquiries of ieee_arithmetic accept a real(10)
    ! argument, and the reference without X stays true (#20689, #20959).
    use, intrinsic :: ieee_arithmetic
    implicit none
    integer, parameter :: xp = 10
    real(xp) :: x, a(3)

    x = 1.0_xp
    a = 1.0_xp

    if (.not. ieee_support_standard(x)) error stop
    if (.not. ieee_support_standard(1.0_xp)) error stop
    if (.not. ieee_support_standard(a(2))) error stop
    if (.not. ieee_support_standard(a)) error stop
    if (.not. ieee_support_sqrt(a)) error stop
    if (.not. ieee_support_denormal(x)) error stop
    if (.not. ieee_support_divide(x)) error stop
    if (.not. ieee_support_sqrt(x)) error stop
    if (.not. ieee_support_io(x)) error stop
    if (.not. ieee_support_rounding(ieee_nearest, x)) error stop
    if (.not. ieee_support_rounding(ieee_to_zero, x)) error stop
    if (.not. ieee_support_standard(x=x)) error stop
    if (.not. ieee_support_rounding(round_value=ieee_up, x=x)) error stop

    if (.not. ieee_support_standard()) error stop
    if (.not. ieee_support_denormal()) error stop
    if (.not. ieee_support_divide()) error stop
    if (.not. ieee_support_sqrt()) error stop
    if (.not. ieee_support_io()) error stop
    if (.not. ieee_support_rounding(ieee_nearest)) error stop

    if (.not. ieee_support_datatype(a)) error stop
    if (.not. ieee_support_inf(a)) error stop
    if (.not. ieee_support_nan(a)) error stop
end program
