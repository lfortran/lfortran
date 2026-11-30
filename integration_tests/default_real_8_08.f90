! DBLE is a value. With -fdefault-real-8, dble of a default real has
! the same kind as the argument and must not alias it.
program default_real_8_08
    implicit none
    real :: x(2)

    x = 1
    call check(dble(x), x)
    if (abs(x(1)) > 1.0e-12) error stop "x(1)"
    if (abs(x(2)) > 1.0e-12) error stop "x(2)"
    print *, "ok"
contains
    subroutine check(a, b)
        double precision, intent(in) :: a(:)
        real, intent(inout) :: b(:)
        b = 0
        if (abs(a(1) - 1.0d0) > 1.0d-12) error stop "aliased"
        if (abs(a(2) - 1.0d0) > 1.0d-12) error stop "aliased"
    end subroutine
end program
