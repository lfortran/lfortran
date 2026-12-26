! A constant real array as the initial value of an integer(1) or integer(2)
! array
module real_array_initializer_01_mod
    implicit none
    integer(1) :: mod_var(2) = -[1.5, -2.75]
    type :: t
        integer(2) :: k(2) = -[1.5, -2.75]
    end type
end module

program real_array_initializer_01
    use real_array_initializer_01_mod
    implicit none
    integer :: i
    real, parameter :: c(3) = [1.5, -2.75, 100.25]
    real(8), parameter :: d(2, 2) = reshape([1.5d0, -2.75d0, 3.0d0, 0.5d0], [2, 2])
    integer(1) :: x(3) = c
    integer(1), parameter :: y(3) = -c
    integer(2) :: z(3) = c*10
    integer(2), parameter :: m(2, 2) = d
    integer(1), save :: n(2, 2) = -d
    integer(1) :: l(3) = -[(i*1.5, i = 1, 3)]
    type(t) :: default
    if (any(mod_var /= [-1, 2])) error stop 1
    if (any(default%k /= [-1, 2])) error stop 2
    if (any(x /= [1, -2, 100])) error stop 3
    if (any(y /= [-1, 2, -100])) error stop 4
    if (any(z /= [15, -27, 1002])) error stop 5
    if (any(m(:, 1) /= [1, -2]) .or. any(m(:, 2) /= [3, 0])) error stop 6
    if (any(n(:, 1) /= [-1, 2]) .or. any(n(:, 2) /= [-3, 0])) error stop 7
    if (any(l /= [-1, -3, -4])) error stop 8
    print *, "ok"
end program
