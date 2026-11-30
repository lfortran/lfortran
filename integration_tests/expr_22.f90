program expr_22
    ! A negative integer exponent uses integer division: I**J = 1/(I**ABS(J)).
    implicit none
    integer :: k
    integer :: bases(3), got(3)
    integer(8) :: k8
    complex :: z
    integer, parameter :: folded = (-1)**(-3)
    real :: r
    complex :: c

    if (folded /= -1) error stop 1

    k = -3
    z = (1.0, 0.0)
    if ((-1)**k /= -1) error stop 2
    if (1**k /= 1) error stop 3
    if ((-1)**(k + 1) /= 1) error stop 4
    if (2**k /= 0) error stop 5
    r = 1.0*(-1)**k
    if (r /= -1.0) error stop 6
    c = z*(-1)**k
    if (c /= (-1.0, 0.0)) error stop 7

    k = -2
    if ((-1)**k /= 1) error stop 8
    if (2**k /= 0) error stop 9
    r = 1.0*(-1)**k
    if (r /= 1.0) error stop 10
    c = z*(-1)**k
    if (c /= (1.0, 0.0)) error stop 11

    k = -1
    if ((-1)**k /= -1) error stop 12
    if (2**k /= 0) error stop 13
    r = 1.0*(-1)**k
    if (r /= -1.0) error stop 14
    c = z*(-1)**k
    if (c /= (-1.0, 0.0)) error stop 15

    k8 = -3_8
    if ((-1_8)**k8 /= -1_8) error stop 16
    if (1_8**k8 /= 1_8) error stop 17
    k8 = -2_8
    if ((-1_8)**k8 /= 1_8) error stop 18

    bases = [1, -1, 2]
    k = -3
    got = bases**k
    if (got(1) /= 1 .or. got(2) /= -1 .or. got(3) /= 0) error stop 19
end program
