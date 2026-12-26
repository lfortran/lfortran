program complex_nan_compare_01
    ! A complex value with a NaN part is /= to every value and == to none
    implicit none
    real(8) :: zero, nan
    complex(8) :: a, b, v(3)
    complex(4) :: s
    logical :: r

    zero = 0
    nan = zero / zero
    a = cmplx(nan, 0d0, 8)
    b = cmplx(0d0, nan, 8)
    s = cmplx(a)

    r = a /= (0d0, 0d0)
    if (.not. r) error stop 1
    r = a == (0d0, 0d0)
    if (r) error stop 2
    if (.not. (b /= (0d0, 0d0))) error stop 3
    if (.not. (a /= a)) error stop 4
    if (a == a) error stop 5
    if (.not. (s /= (0.0, 0.0))) error stop 6
    if (.not. (a /= 0)) error stop 7
    if (.not. (nan /= b)) error stop 8

    v = [(1d0, 2d0), a, (0d0, 0d0)]
    if (count(v /= (0d0, 0d0)) /= 2) error stop 9
    if (count(v == v) /= 2) error stop 10

    ! ordinary values
    b = (1d0, 2d0)
    if (b /= (1d0, 2d0)) error stop 11
    if (.not. (b /= (1d0, 3d0))) error stop 12
    if (.not. (b /= (2d0, 2d0))) error stop 13
    print *, "ok"
end program
