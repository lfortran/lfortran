subroutine entry_param_sub(x, y)
    implicit none
    double precision, intent(in) :: x
    double precision, intent(out) :: y
    double precision, parameter :: alpinv = 137.03598956d0
    double precision, parameter :: alphfs = 1.0d0 / alpinv
    double precision, parameter :: clight = 2.0d0 * alpinv

    y = x * alphfs
    return

    entry entry_param_alt(x, y)
    y = x * clight
end subroutine

program entry_parameter_01
    implicit none
    double precision :: y1, y2

    call entry_param_sub(137.03598956d0, y1)
    if (abs(y1 - 1.0d0) > 1.0d-12) error stop 1

    call entry_param_alt(1.0d0, y2)
    if (abs(y2 - 274.07197912d0) > 1.0d-10) error stop 2

    print *, "ok"
end program
