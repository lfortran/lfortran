program minmax_03
    use, intrinsic :: ieee_arithmetic, only: ieee_is_nan
    implicit none
    double precision :: nan8, one8, two8, neg8, zero8
    double precision :: a8(2), b8(2), r8(2)
    real :: nan4, one4, two4, neg4, zero4

    zero8 = 0.0d0
    nan8 = zero8 / zero8
    one8 = 1.0d0
    two8 = 2.0d0
    neg8 = -5.0d0

    ! Double precision: 2-arg and 3-arg max/min with NaN before a finite arg
    if (max(nan8, one8) /= one8) error stop 1
    if (min(nan8, one8) /= one8) error stop 2
    if (max(nan8, one8, two8) /= two8) error stop 3
    if (min(nan8, two8, one8) /= one8) error stop 4
    if (max(one8, nan8, two8) /= two8) error stop 5
    if (min(two8, nan8, one8) /= one8) error stop 6
    if (max(nan8, nan8, one8) /= one8) error stop 7
    if (min(nan8, nan8, one8) /= one8) error stop 8
    if (max(nan8, neg8) /= neg8) error stop 9
    if (min(nan8, neg8) /= neg8) error stop 10
    if (.not. ieee_is_nan(max(nan8, nan8))) error stop 11
    if (.not. ieee_is_nan(min(nan8, nan8))) error stop 12
    if (.not. ieee_is_nan(max(nan8, nan8, nan8))) error stop 13
    if (.not. ieee_is_nan(min(nan8, nan8, nan8))) error stop 14

    ! Single precision
    zero4 = 0.0
    nan4 = zero4 / zero4
    one4 = 1.0
    two4 = 2.0
    neg4 = -3.0
    if (max(nan4, one4) /= one4) error stop 15
    if (min(nan4, one4) /= one4) error stop 16
    if (max(nan4, one4, two4) /= two4) error stop 17
    if (min(nan4, two4, one4) /= one4) error stop 18
    if (max(nan4, neg4) /= neg4) error stop 19
    if (min(nan4, neg4) /= neg4) error stop 20
    if (.not. ieee_is_nan(max(nan4, nan4))) error stop 21
    if (.not. ieee_is_nan(min(nan4, nan4))) error stop 22

    ! Specific intrinsics
    if (amax1(nan4, one4) /= one4) error stop 23
    if (amin1(nan4, one4) /= one4) error stop 24
    if (dmax1(nan8, one8) /= one8) error stop 25
    if (dmin1(nan8, one8) /= one8) error stop 26

    ! Function-call arguments (wrapper function instantiation path)
    if (max(make_nan8(), one8) /= one8) error stop 27
    if (min(make_nan8(), one8) /= one8) error stop 28
    if (max(make_nan8(), one8, two8) /= two8) error stop 29
    if (min(make_nan8(), two8, one8) /= one8) error stop 30
    if (.not. ieee_is_nan(max(make_nan8(), make_nan8()))) error stop 31
    if (.not. ieee_is_nan(min(make_nan8(), make_nan8()))) error stop 32

    ! Elemental array evaluation
    a8 = [nan8, nan8]
    b8 = [one8, nan8]
    r8 = max(a8, b8)
    if (r8(1) /= one8 .or. .not. ieee_is_nan(r8(2))) error stop 33
    r8 = min(a8, b8)
    if (r8(1) /= one8 .or. .not. ieee_is_nan(r8(2))) error stop 34

    print *, max(nan8, one8)
contains
    double precision function make_nan8()
        double precision :: z
        z = 0.0d0
        make_nan8 = z / z
    end function make_nan8
end program minmax_03
