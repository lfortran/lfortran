! real(16) and complex(16) elements are truncated in their own precision:
! rounded to double, they would be out of the range of the integer
module array_conversion_precision_01_m
    implicit none
    integer(1) :: m1(2) = [127.99999999999999999999999999_16, -128.99999999999999999999999999_16]
    integer(8), parameter :: m8(2) = [real(huge(1_8), 16), -real(huge(1_8), 16)]
end module

program array_conversion_precision_01
    use array_conversion_precision_01_m
    implicit none
    integer(1) :: k1(2) = [127.99999999999999999999999999_16, -128.99999999999999999999999999_16]
    integer(2), parameter :: k2(1) = [32767.99999999999999999999999_16]
    integer(4) :: k4(1) = [2147483647.99999999999999999999_16]
    integer(8) :: k8(2) = [real(huge(1_8), 16), -real(huge(1_8), 16) - 1]
    integer(8) :: z8(2) = [cmplx(huge(1_8), 1, 16), cmplx(9007199254740993_8, 1, 16)]
    integer(8), parameter :: s8 = 9007199254740993.0_16
    integer(8), parameter :: c8 = (9007199254740993.0_16, 1.0_16)
    integer(1) :: n1(2)

    if (any(m1 /= [127, -128])) error stop 1
    if (any(m8 /= [huge(1_8), -huge(1_8)])) error stop 2
    if (any(k1 /= [127, -128])) error stop 3
    if (k2(1) /= 32767) error stop 4
    if (k4(1) /= 2147483647) error stop 5
    if (k8(1) /= huge(1_8) .or. k8(2) /= -huge(1_8) - 1) error stop 6
    if (z8(1) /= huge(1_8) .or. z8(2) /= 9007199254740993_8) error stop 7
    if (s8 /= 9007199254740993_8) error stop 8
    if (c8 /= 9007199254740993_8) error stop 9
    n1 = [127.99999999999999999999999999_16, -0.5_16]
    if (any(n1 /= [127, 0])) error stop 10
    print *, "ok"
end program
