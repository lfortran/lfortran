program equivalence_51
    implicit none
    real :: r(2), r1, r2, x, res
    equivalence (r(1), r1), (r(2), r2)

    integer :: ia(2), i1, i2, ires
    equivalence (ia(1), i1), (ia(2), i2)

    double precision :: d(2), d1
    equivalence (d(1), d1)

    real, target :: t
    real, pointer :: p

    r = [4.0, 2.0]
    x = 3.0

    ! Case A: EQUIVALENCEd scalar as first argument
    res = min(r1, x)
    if (abs(res - 3.0) > 1.0e-6) error stop 1
    res = max(r1, 5.0)
    if (abs(res - 5.0) > 1.0e-6) error stop 2

    ! Case B: EQUIVALENCEd scalar as second argument and in arithmetic expressions
    res = min(3.0, r1)
    if (abs(res - 3.0) > 1.0e-6) error stop 3
    res = max(5.0, r1)
    if (abs(res - 5.0) > 1.0e-6) error stop 4
    res = min(r1, 3.0) / 10.0
    if (abs(res - 0.3) > 1.0e-6) error stop 5
    res = max(r1, 5.0) / 10.0
    if (abs(res - 0.5) > 1.0e-6) error stop 6

    ! Multiple arguments and both arguments EQUIVALENCEd
    res = min(r1, r2)
    if (abs(res - 2.0) > 1.0e-6) error stop 7
    res = max(r1, r2)
    if (abs(res - 4.0) > 1.0e-6) error stop 8
    res = min(r1, x, r2)
    if (abs(res - 2.0) > 1.0e-6) error stop 9
    res = max(r2, x, r1)
    if (abs(res - 4.0) > 1.0e-6) error stop 10

    ! Direct print statements (as in original reproducers)
    print *, min(r1, x), max(r1, 5.0)
    print *, min(3.0, r1), min(r1, 3.0) / 10.0

    ! Integer EQUIVALENCEd scalars
    ia = [10, 4]
    ires = min(i1, 7)
    if (ires /= 7) error stop 11
    ires = min(7, i1)
    if (ires /= 7) error stop 12
    ires = max(i1, i2)
    if (ires /= 10) error stop 13
    ires = min(i1, i2) + 1
    if (ires /= 5) error stop 14

    ! Double precision EQUIVALENCEd scalar
    d = [4.0d0, 2.0d0]
    if (abs(min(d1, 3.0d0) - 3.0d0) > 1.0d-12) error stop 15
    if (abs(max(3.0d0, d1) - 4.0d0) > 1.0d-12) error stop 16

    ! With a function call argument (wrapper instantiation path)
    res = min(r1, identity_real(3.0))
    if (abs(res - 3.0) > 1.0e-6) error stop 17
    res = max(r1, identity_real(5.0))
    if (abs(res - 5.0) > 1.0e-6) error stop 18

    ! Regular Fortran scalar pointer
    t = 4.0
    p => t
    if (abs(min(p, 3.0) - 3.0) > 1.0e-6) error stop 19
    if (abs(min(3.0, p) - 3.0) > 1.0e-6) error stop 20
    if (abs(max(p, 5.0) - 5.0) > 1.0e-6) error stop 21

contains

    real function identity_real(v)
        real, intent(in) :: v
        identity_real = v
    end function

end program
