! Scalar pointer as the leftmost operand of an expression passed to an
! intrinsic or to a procedure with a non-VALUE dummy (#17051)
module pointer_28_m
    implicit none
contains
    function f(x, alpha) result(r)
        real(8), intent(in) :: x
        real(8), pointer, intent(in) :: alpha
        real(8) :: r
        r = log(alpha * x)
    end function f

    subroutine s(x, r)
        real(8), intent(in) :: x
        real(8), intent(out) :: r
        r = x
    end subroutine s
end module pointer_28_m

program pointer_28
    use pointer_28_m
    implicit none
    real(8), target :: a
    real(8), pointer :: p
    complex(8), target :: z
    complex(8), pointer :: q
    real(8) :: r
    a = 2.0d0
    p => a
    z = (2.0d0, 0.0d0)
    q => z
    print '(f10.6)', log(p * 3.0d0)
    print '(f10.6)', f(3.0d0, p)
    if (abs(log(p * 3.0d0) - log(6.0d0)) > 1.0d-12) error stop 1
    if (abs(f(3.0d0, p) - log(6.0d0)) > 1.0d-12) error stop 2
    if (abs(log(p) - log(2.0d0)) > 1.0d-12) error stop 3
    if (abs(log(p + 0.0d0) - log(2.0d0)) > 1.0d-12) error stop 4
    if (abs(log(3.0d0 * p) - log(6.0d0)) > 1.0d-12) error stop 5
    if (abs(log((p)) - log(2.0d0)) > 1.0d-12) error stop 6
    if (abs(sqrt(p * 3.0d0) - sqrt(6.0d0)) > 1.0d-12) error stop 7
    if (abs(exp(p * 3.0d0) - exp(6.0d0)) > 1.0d-9) error stop 8
    if (abs(log10(p * 5.0d0) - 1.0d0) > 1.0d-12) error stop 9
    if (abs(atan2(p - 2.0d0, 1.0d0)) > 1.0d-12) error stop 10
    if (abs(hypot(p * 1.5d0, 4.0d0) - 5.0d0) > 1.0d-12) error stop 11
    if (aint(p * 1.75d0) /= 3.0d0) error stop 12
    if (nint(p * 1.75d0) /= 4) error stop 13
    if (abs(mod(p * 3.5d0, 4.0d0) - 3.0d0) > 1.0d-12) error stop 14
    if (int(p / 0.5d0) /= 4) error stop 15
    if (abs(abs(q * 1.5d0) - 3.0d0) > 1.0d-12) error stop 16
    if (abs(log(q * 3.0d0) - log((6.0d0, 0.0d0))) > 1.0d-12) error stop 17
    call s(p * 3.0d0, r)
    if (abs(r - 6.0d0) > 1.0d-12) error stop 18
end program pointer_28
