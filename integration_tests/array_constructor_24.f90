program array_constructor_24
    ! Array constructors of constants, folded to array constants, are
    ! assigned to arrays of several types and passed as actual arguments.
    implicit none
    real :: a(3), b(0:2), s
    integer :: k(4)
    real(8) :: d(2)
    integer :: j

    a = [1.0, 2.0, 3.0]
    if (a(1) /= 1.0) error stop
    if (a(2) /= 2.0) error stop
    if (a(3) /= 3.0) error stop

    b = [1.0, 2.0, 3.0]
    if (b(0) /= 1.0 .or. b(2) /= 3.0) error stop

    a = [1.0, 2.0, 3.0] + 1.0
    if (a(1) /= 2.0 .or. a(3) /= 4.0) error stop

    k = [10, 20, 30, 40]
    if (k(1) /= 10) error stop
    if (k(4) /= 40) error stop

    d = [1.5d0, 2.5d0]
    if (d(1) /= 1.5d0) error stop
    if (d(2) /= 2.5d0) error stop

    do j = 1, 2
        k = [5, 6, 7, 8]
        a = [4.0, 5.0, 6.0]
        if (k(j) /= j + 4) error stop
    end do
    if (k(4) /= 8) error stop
    if (a(3) /= 6.0) error stop

    call check_sum([1.0, 2.0], 3.0)
    call check_sum([0.5, 0.25, 0.25], 1.0)
    s = total([1.0, 2.0, 4.0])
    if (s /= 7.0) error stop
    print *, [1.0, 2.0, 3.0]
    print *, a(2), k(4), d(2)

contains

    real function total(v)
        real, intent(in) :: v(:)
        integer :: i
        total = 0
        do i = 1, size(v)
            total = total + v(i)
        end do
    end function

    subroutine check_sum(v, expected)
        real, intent(in) :: v(:)
        real, intent(in) :: expected
        real :: s
        integer :: i
        s = 0
        do i = 1, size(v)
            s = s + v(i)
        end do
        if (s /= expected) error stop
    end subroutine

end program
