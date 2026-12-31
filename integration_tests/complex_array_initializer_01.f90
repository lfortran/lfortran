! A constant complex array as the initial value of a real or integer array
module complex_array_initializer_01_mod
    implicit none
    integer, private :: i
    real :: mod_var(2) = -[(cmplx(i, 2*i), i = 1, 2)]
    integer :: mod_int(2) = [(cmplx(i, 2*i), i = 1, 2)] + 1
    real, parameter :: mod_const(2) = [(1.5, 2.0), (-2.75, 4.0)]
    type :: t
        real :: r(2) = -[cmplx(1.5, 2), cmplx(2.75, 4)]
        integer :: k(2) = [cmplx(1.5, 2), cmplx(-2.75, 4)]
    end type
end module

program complex_array_initializer_01
    use complex_array_initializer_01_mod
    implicit none
    integer :: i
    complex, parameter :: c(2, 2) = reshape([(1.5, 2.), (2.5, 4.), (3.5, 1.), (4.5, 0.)], [2, 2])
    real :: x(2) = -[(cmplx(i, 2*i), i = 1, 2)]
    integer :: k(2) = [(cmplx(i, 2*i), i = 1, 2)] + 1
    real, parameter :: xc(2) = -[(cmplx(i, 2*i), i = 1, 2)]
    integer, parameter :: kc(2) = [(cmplx(i, 2), i = 1, 2)]
    real(8) :: d(2) = [cmplx(1.5, 2), cmplx(2.75, 4)]
    real :: s(2) = [cmplx(1.5d0, 2, 8), cmplx(2.75d0, 4, 8)]
    integer(8) :: k8(2) = [cmplx(-1.75d0, 2, 8), cmplx(2.0d0**40, 4, 8)]
    integer(1) :: k1(2) = -[cmplx(-1.75, 2), cmplx(100, 4)]
    real, parameter :: m(2, 2) = c
    real :: v(2, 2) = c*2
    integer, parameter :: n(2, 2) = c
    real, parameter :: bounds(-1:0) = c(:, 1)
    real :: empty(0) = [complex ::]
    type(t) :: default

    if (any(mod_var /= [-1, -2])) error stop 1
    if (any(mod_int /= [2, 3])) error stop 2
    if (any(mod_const /= [1.5, -2.75])) error stop 3
    if (any(default%r /= [-1.5, -2.75])) error stop 4
    if (any(default%k /= [1, -2])) error stop 5
    if (any(x /= [-1, -2])) error stop 6
    if (any(k /= [2, 3])) error stop 7
    if (any(xc /= [-1, -2])) error stop 8
    if (any(kc /= [1, 2])) error stop 9
    if (any(d /= [1.5d0, 2.75d0])) error stop 10
    if (any(s /= [1.5, 2.75])) error stop 11
    if (any(k8 /= [-1_8, 2_8**40])) error stop 12
    if (any(k1 /= [1, -100])) error stop 13
    if (any(m(:, 2) /= [3.5, 4.5])) error stop 14
    if (any(v(:, 1) /= [3, 5])) error stop 15
    if (any(n(2, :) /= [2, 4])) error stop 16
    if (bounds(-1) /= 1.5 .or. bounds(0) /= 2.5) error stop 17
    if (size(empty) /= 0) error stop 18
    call check(-1.0)
    call check(9.0)
    print *, "ok"
contains
    subroutine check(expected)
        real, intent(in) :: expected
        real :: y(2) = -[(cmplx(i, 2*i), i = 1, 2)]
        integer, save :: l(2) = [(cmplx(i, 2*i), i = 1, 2)]
        if (y(1) /= expected .or. y(2) /= -2) error stop 19
        if (any(l /= [1, 2])) error stop 20
        y(1) = 9
    end subroutine
end program
