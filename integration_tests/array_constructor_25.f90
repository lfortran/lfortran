program array_constructor_25
    ! Array constructors that are not constants: of variables, of other
    ! arrays and of implied-do loops, assigned and passed as arguments.
    implicit none
    real :: a(3), x, y, z
    integer :: i, n, k(5), m(4)

    x = 1.0
    y = 2.0
    z = 3.0
    a = [x, y, z]
    if (a(1) /= 1.0) error stop
    if (a(2) /= 2.0) error stop
    if (a(3) /= 3.0) error stop

    a = [(i*1.5, i=1,3)]
    if (a(1) /= 1.5) error stop
    if (a(3) /= 4.5) error stop

    n = 4
    k = [n, (2*i, i=1,n)]
    if (k(1) /= 4) error stop
    if (k(2) /= 2) error stop
    if (k(5) /= 8) error stop

    k = [(i, i=n+1,1,-1)]
    if (k(1) /= 5) error stop
    if (k(5) /= 1) error stop

    m = [7, 8, 9, 10]
    k = [m, n]
    if (k(1) /= 7) error stop
    if (k(4) /= 10) error stop
    if (k(5) /= 4) error stop

    call check_sum([x, y, z], 6.0)
    call check_sum([(x*i, i=1,n)], 10.0)
    print *, a(2), k(5)

contains

    subroutine check_sum(v, expected)
        real, intent(in) :: v(:)
        real, intent(in) :: expected
        real :: s
        integer :: j
        s = 0
        do j = 1, size(v)
            s = s + v(j)
        end do
        if (s /= expected) error stop
    end subroutine

end program
