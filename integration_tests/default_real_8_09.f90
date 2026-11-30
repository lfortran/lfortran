! DBLE of double precision is a value, not the argument, with no
! default-kind flag.
program default_real_8_09
    implicit none
    double precision :: x(2)

    x = 1.0d0
    call check(dble(x), x)
    if (abs(x(1)) > 1.0d-12) error stop "x(1)"
    if (abs(x(2)) > 1.0d-12) error stop "x(2)"
    print *, "ok"
contains
    subroutine check(a, b)
        double precision, intent(in) :: a(:)
        double precision, intent(inout) :: b(:)
        b = 0
        if (abs(a(1) - 1.0d0) > 1.0d-12) error stop "aliased"
        if (abs(a(2) - 1.0d0) > 1.0d-12) error stop "aliased"
    end subroutine
end program
