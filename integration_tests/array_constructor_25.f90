program array_constructor_25
    ! Array constructors that are not constants: of variables, of other
    ! arrays and of implied-do loops, assigned and passed as arguments.
    implicit none
    real :: a(3), b(2), x, y, z, s
    integer :: i, n, k(5), m(4), k3(3), k6(6), e(0), k1(1)

    x = 1.0
    y = 2.0
    z = 3.0
    a = [x, y, z]
    if (a(1) /= 1.0) error stop
    if (a(2) /= 2.0) error stop
    if (a(3) /= 3.0) error stop

    a = [x, y, z] * 2.0
    if (a(1) /= 2.0 .or. a(3) /= 6.0) error stop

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

    k1 = [e, 42]
    if (k1(1) /= 42) error stop

    k3 = [1, 2, 3]
    k3 = [k3(3), k3(2), k3(1)]
    if (k3(1) /= 3 .or. k3(3) /= 1) error stop

    k6 = [([i, -i], i=1,3)]
    if (k6(1) /= 1 .or. k6(2) /= -1 .or. k6(5) /= 3 .or. k6(6) /= -3) error stop

    call check_sum([x, y, z], 6.0)
    call check_sum([(x*i, i=1,n)], 10.0)

    ! Function calls taking constructors: whole RHS, arithmetic expr, nested in constructor
    s = total([x, y])
    if (s /= 3.0) error stop
    s = total([x, y]) + total([(x*i, i=1,2)])
    if (s /= 6.0) error stop
    b = [total([x, y]), x]
    if (b(1) /= 3.0 .or. b(2) /= 1.0) error stop

    ! ELSE IF condition with constructor
    x = 4.0
    y = 1.0
    if (x > 100.0) then
        error stop
    else if (total([x, y, 1.0]) > 5.5) then
        s = 1.0
    else
        s = 2.0
    end if
    if (s /= 1.0) error stop

    ! SELECT CASE body with constructors
    x = 1.0
    y = 2.0
    n = 1
    select case (n)
    case (1)
        x = 5.0
        b = [x, y]
        call check_sum([x, y], 7.0)
    case default
        b = [y, x]
    end select
    if (b(1) /= 5.0 .or. b(2) /= 2.0) error stop

    print *, [x, y, z]
    print *, a(2), k(5)

contains

    real function total(v)
        real, intent(in) :: v(:)
        integer :: j
        total = 0
        do j = 1, size(v)
            total = total + v(j)
        end do
    end function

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
