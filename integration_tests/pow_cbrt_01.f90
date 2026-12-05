program pow_cbrt_01
    implicit none
    real(4), parameter :: onet4 = 1.0_4 / 3.0_4
    real(4), parameter :: monet4 = -1.0_4 / 3.0_4
    real(8), parameter :: onet8 = 1.0_8 / 3.0_8
    real(8), parameter :: monet8 = -1.0_8 / 3.0_8

    real(4) :: x4, y4, a4(4), b4(4), c4(4)
    real(8) :: x8, y8, a8(4), b8(4), c8(4)
    integer :: i

    ! Scalar real(4) tests
    x4 = 27.0_4
    y4 = x4**(1.0_4 / 3.0_4)
    if (abs(y4 - 3.0_4) > 1.0e-5_4) error stop 1

    y4 = x4**(-1.0_4 / 3.0_4)
    if (abs(y4 - 1.0_4 / 3.0_4) > 1.0e-5_4) error stop 2

    y4 = x4**onet4
    if (abs(y4 - 3.0_4) > 1.0e-5_4) error stop 3

    y4 = x4**(-onet4)
    if (abs(y4 - 1.0_4 / 3.0_4) > 1.0e-5_4) error stop 4

    y4 = x4**monet4
    if (abs(y4 - 1.0_4 / 3.0_4) > 1.0e-5_4) error stop 5

    x4 = 0.0_4
    y4 = x4**(1.0_4 / 3.0_4)
    if (y4 /= 0.0_4) error stop 6

    ! Scalar real(8) tests
    x8 = 64.0_8
    y8 = x8**(1.0_8 / 3.0_8)
    if (abs(y8 - 4.0_8) > 1.0e-12_8) error stop 7

    y8 = x8**(-1.0_8 / 3.0_8)
    if (abs(y8 - 0.25_8) > 1.0e-12_8) error stop 8

    y8 = x8**onet8
    if (abs(y8 - 4.0_8) > 1.0e-12_8) error stop 9

    y8 = x8**(-onet8)
    if (abs(y8 - 0.25_8) > 1.0e-12_8) error stop 10

    y8 = x8**monet8
    if (abs(y8 - 0.25_8) > 1.0e-12_8) error stop 11

    x8 = 0.0_8
    y8 = x8**(1.0_8 / 3.0_8)
    if (y8 /= 0.0_8) error stop 12

    ! Array real(4) tests
    a4 = [1.0_4, 8.0_4, 27.0_4, 64.0_4]
    b4 = a4**(1.0_4 / 3.0_4)
    c4 = a4**(-onet4)
    do i = 1, 4
        if (abs(b4(i) - real(i, 4)) > 1.0e-5_4) error stop 13
        if (abs(c4(i) - 1.0_4 / real(i, 4)) > 1.0e-5_4) error stop 14
    end do

    ! Array real(8) tests
    a8 = [1.0_8, 8.0_8, 27.0_8, 64.0_8]
    b8 = a8**onet8
    c8 = a8**(-1.0_8 / 3.0_8)
    do i = 1, 4
        if (abs(b8(i) - real(i, 8)) > 1.0e-12_8) error stop 15
        if (abs(c8(i) - 1.0_8 / real(i, 8)) > 1.0e-12_8) error stop 16
    end do

    print *, "ok"
end program
