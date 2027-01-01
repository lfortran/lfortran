program implicit_typing_29
    ! The two ends of an IMPLICIT letter range may differ in case
    implicit double precision (a-H, O-z)
    dimension ex(2)
    ex = 3
    if (kind(ex) /= kind(1d0)) error stop 1
    if (kind(hx) /= kind(1d0)) error stop 2
    if (kind(ox) /= kind(1d0)) error stop 3
    if (kind(zx) /= kind(1d0)) error stop 4
    if (abs(dsqrt(ex(1) * ex(2)) - 3d0) > 1d-14) error stop 5
    ! The letters outside of the ranges keep the default type
    ix = 7
    nx = 2
    if (ix / nx /= 3) error stop 6
    call s(3, ex)
contains
    subroutine s(np, x)
        implicit real (O-z), complex (A-c)
        double precision x(np - 1)
        if (size(x) /= 2) error stop 7
        if (kind(px) /= kind(1.0)) error stop 8
        if (aimag(cmplx(bx)) > huge(1.0)) error stop 9
        cx = (1.0, 2.0)
        if (abs(aimag(cx) - 2.0) > 1e-6) error stop 10
    end subroutine
end program
