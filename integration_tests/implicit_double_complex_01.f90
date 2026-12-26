! IMPLICIT with the type DOUBLE COMPLEX, for variables, dummy arguments and
! arrays declared with DIMENSION, and for functions without a type of their own
module implicit_double_complex_01_m
implicit double complex (z)
save zstate
contains

    subroutine set_state(z)
        zstate = 2*z
    end subroutine

    subroutine get_state_plus(k, zresult)
        integer, intent(in) :: k
        intent(out) zresult
        zresult = zstate + k
    end subroutine

    function zhalf(x)
        double precision, intent(in) :: x
        zhalf = cmplx(x, -x, 8)/2
    end function

end module

subroutine largest(w, n, big)
    implicit double complex (t-y), integer (i-n)
    dimension w(n)
    double precision :: big
    big = 0
    do i = 1, n
        t = w(i)
        big = max(big, abs(t))
    end do
end subroutine

function third(x)
    implicit double complex (t)
    double precision :: x
    third = cmplx(x, 2*x, 8)/3
end function

program implicit_double_complex_01
    use implicit_double_complex_01_m, only: set_state, get_state_plus, zhalf
    implicit double complex (c), double precision (d), complex (e)
    dimension c(3)
    external largest
    double complex third

    if (kind(c1) /= kind(1d0)) error stop 1
    if (kind(e1) /= kind(1.0)) error stop 2
    c1 = (1d0, 2d0)/3
    if (abs(real(c1, 8) - 1d0/3) > 1d-15) error stop 3
    if (abs(aimag(c1) - 2d0/3) > 1d-15) error stop 4

    c = [(3d0, 4d0), (-6d0, 8d0), (1d0, 1d0)]
    call largest(c, 3, dmax)
    if (abs(dmax - 10) > 1d-14) error stop 5

    call set_state(c1)
    call get_state_plus(1, c1)
    if (abs(3*c1 - (5d0, 4d0)) > 1d-14) error stop 6

    if (kind(zhalf(1d0)) /= kind(1d0)) error stop 7
    if (abs(zhalf(0.2d0) - (0.1d0, -0.1d0)) > 1d-15) error stop 8
    if (abs(third(1d0) - c1 - (-4d0, -2d0)/3) > 1d-14) error stop 9
end program
