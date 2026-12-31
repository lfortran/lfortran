program test_ieee_rounding_mode_01
    use, intrinsic :: ieee_arithmetic
    implicit none

    real(8) :: x, y, up, dn, tz, nr
    real(8) :: neg_x, neg_up, neg_dn, neg_tz
    real(8) :: sq_up, sq_dn
    real(4) :: fx, fy, fup, fdn
    type(ieee_round_type) :: r

    ! Platform support queries for the four standard rounding modes
    if (.not. ieee_support_rounding(ieee_nearest)) error stop 1
    if (.not. ieee_support_rounding(ieee_to_zero)) error stop 2
    if (.not. ieee_support_rounding(ieee_up)) error stop 3
    if (.not. ieee_support_rounding(ieee_down)) error stop 4
    if (.not. ieee_support_rounding(ieee_up, x)) error stop 5
    if (.not. ieee_support_rounding(ieee_down, fx)) error stop 6

    ! Default rounding mode is round-to-nearest
    call ieee_get_rounding_mode(r)
    if (r /= ieee_nearest) error stop 7

    x = 1.0d0
    y = 3.0d0
    neg_x = -1.0d0
    fx = 1.0
    fy = 3.0

    ! Round upward (+inf)
    call ieee_set_rounding_mode(ieee_up)
    call ieee_get_rounding_mode(r)
    if (r /= ieee_up) error stop 8
    up = x / y
    neg_up = neg_x / y
    sq_up = sqrt(2.0d0 * x)
    fup = fx / fy

    ! Round downward (-inf)
    call ieee_set_rounding_mode(ieee_down)
    call ieee_get_rounding_mode(r)
    if (r /= ieee_down) error stop 9
    dn = x / y
    neg_dn = neg_x / y
    sq_dn = sqrt(2.0d0 * x)
    fdn = fx / fy

    if (.not. (up > dn)) error stop 10
    if (.not. (neg_up > neg_dn)) error stop 11
    if (.not. (sq_up > sq_dn)) error stop 12
    if (.not. (fup > fdn)) error stop 13

    ! Round toward zero
    call ieee_set_rounding_mode(ieee_to_zero)
    call ieee_get_rounding_mode(r)
    if (r /= ieee_to_zero) error stop 14
    tz = x / y
    neg_tz = neg_x / y
    if (tz /= dn) error stop 15
    if (neg_tz /= neg_up) error stop 16

    ! Restore round to nearest
    call ieee_set_rounding_mode(ieee_nearest)
    call ieee_get_rounding_mode(r)
    if (r /= ieee_nearest) error stop 17
    nr = x / y
    if (nr /= dn) error stop 18

    ! Also verify rounding mode changes inside a subroutine
    call check_in_subroutine(x, y)

    ! Confirm subroutine restored default rounding mode
    call ieee_get_rounding_mode(r)
    if (r /= ieee_nearest) error stop 19

contains

    subroutine check_in_subroutine(a, b)
        real(8), intent(in) :: a, b
        real(8) :: r_up, r_dn
        type(ieee_round_type) :: mode

        call ieee_set_rounding_mode(ieee_up)
        call ieee_get_rounding_mode(mode)
        if (mode /= ieee_up) error stop 20
        r_up = a / b

        call ieee_set_rounding_mode(ieee_down)
        call ieee_get_rounding_mode(mode)
        if (mode /= ieee_down) error stop 21
        r_dn = a / b

        if (.not. (r_up > r_dn)) error stop 22

        call ieee_set_rounding_mode(ieee_nearest)
    end subroutine check_in_subroutine

end program test_ieee_rounding_mode_01
