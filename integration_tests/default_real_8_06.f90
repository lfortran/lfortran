! SNGL is a value. With -fdefault-real-8, sngl of a real(8) array must
! not alias the argument: the intent(inout) write is not seen through it.
program default_real_8_06
    implicit none
    real(8) :: x(2)

    x = 1.0_8
    call check(sngl(x), x)
    if (abs(x(1)) > 1.0e-12) error stop "x(1)"
    if (abs(x(2)) > 1.0e-12) error stop "x(2)"
    print *, "ok"
contains
    subroutine check(a, b)
        real, intent(in) :: a(:)
        real, intent(inout) :: b(:)
        b = 0
        if (abs(a(1) - 1.0) > 1.0e-12) error stop "aliased"
        if (abs(a(2) - 1.0) > 1.0e-12) error stop "aliased"
    end subroutine
end program
