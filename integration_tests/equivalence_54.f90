module equivalence_54_const
    real, parameter :: p0 = 100000.0
    integer, parameter :: idx = 2
end module

module equivalence_54_mod
    use equivalence_54_const
    real :: host_var = 55.0
contains
    subroutine intrpl(out_val)
        real, intent(out) :: out_val
        equivalence (p0, x3)
        p0 = 42.0
        out_val = x3
    end subroutine

    subroutine intrpl_host(out_val)
        real, intent(out) :: out_val
        equivalence (host_var, y3)
        host_var = 77.0
        out_val = y3
    end subroutine

    subroutine intrpl_common(out_val)
        real, intent(out) :: out_val
        common /equivalence_54_blk/ c1
        equivalence (c1, p0)
        p0 = 88.0
        out_val = c1
    end subroutine

    subroutine intrpl_subscript(out_val)
        real, intent(out) :: out_val
        real :: a(3), s
        equivalence (a(idx), s)
        a = [1.0, 2.0, 3.0]
        s = 99.0
        out_val = a(2)
    end subroutine
end module

program equivalence_54
    use equivalence_54_mod
    implicit none
    real :: v1, v2, v3, v4

    call intrpl(v1)
    if (abs(v1 - 42.0) > 1e-6) error stop 1
    if (abs(p0 - 100000.0) > 1e-6) error stop 2

    call intrpl_host(v2)
    if (abs(v2 - 77.0) > 1e-6) error stop 3
    if (abs(host_var - 55.0) > 1e-6) error stop 4

    call intrpl_common(v3)
    if (abs(v3 - 88.0) > 1e-6) error stop 5
    if (abs(p0 - 100000.0) > 1e-6) error stop 6

    call intrpl_subscript(v4)
    if (abs(v4 - 99.0) > 1e-6) error stop 7

    print *, v1, v2, v3, v4, p0, host_var
end program
