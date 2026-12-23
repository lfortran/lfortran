program opt_level_02
    use, intrinsic :: ieee_arithmetic, only: ieee_is_nan, ieee_quiet_nan, ieee_value
    implicit none
    real(8) :: x, y

    ! Under -O2 (without --fast / -Ofast), IEEE NaN semantics must be preserved.
    x = ieee_value(0.0d0, ieee_quiet_nan)
    y = x + 1.0d0
    if (.not. ieee_is_nan(x)) error stop
    if (.not. ieee_is_nan(y)) error stop
    if (x == x) error stop
    if (.not. (x /= x)) error stop
    print *, "ok"
end program
