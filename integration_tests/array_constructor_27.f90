program array_constructor_27
    ! A rank-2 array expression that is not a variable, as a value of an
    ! array constructor
    implicit none
    integer :: b(2, 2), z(4), y(8), i
    real :: a(3, 2)
    real :: r(6)
    b = reshape([1, 2, 3, 4], [2, 2])
    z = [-b]
    if (any(z /= [-1, -2, -3, -4])) error stop
    a = reshape([1., 2., 3., 4., 5., 6.], [3, 2])
    r = [a * 2.0]
    if (size(r) /= 6 .or. sum(r) /= 42.) error stop
    y = [(-b * i, i = 1, 2)]
    if (any(y /= [-1, -2, -3, -4, -2, -4, -6, -8])) error stop
    call check(b)
    call check_char(reshape(['ab', 'cd', 'ef', 'gh'], [2, 2]))
contains
    subroutine check(x)
        integer, intent(in) :: x(:, :)
        integer :: w(4), v(8), u(1, 4)
        w = [-x]
        if (any(w /= [-1, -2, -3, -4])) error stop
        u = reshape(x, [1, 4])
        w = [-u]
        if (any(w /= [-1, -2, -3, -4])) error stop
        v = [(-x * i, i = 1, 2)]
        if (any(v /= [-1, -2, -3, -4, -2, -4, -6, -8])) error stop
        v = [(spread(x(:, 1), 1, 2), i = 1, 2)]
        if (any(v /= [1, 1, 2, 2, 1, 1, 2, 2])) error stop
    end subroutine
    subroutine check_char(c)
        character(len=*), intent(in) :: c(:, :)
        character(len=3) :: s(8)
        s = [(c // 'x', i = 1, 2)]
        if (any(s /= ['abx', 'cdx', 'efx', 'ghx', 'abx', 'cdx', 'efx', 'ghx'])) error stop
    end subroutine
end program
