program array_constructor_26
    ! Array constructors and array expressions in DO WHILE conditions must
    ! be re-evaluated on every iteration.
    implicit none
    real :: x, y, a(2)
    integer :: n

    x = 0.0
    y = 1.0
    n = 0
    do while (total([x, y]) < 5.0)
        x = x + 1.0
        n = n + 1
        if (n == 2) cycle
        if (n > 100) exit
    end do
    if (n /= 4) error stop 1

    a = [0.0, 1.0]
    n = 0
    do while (total(a + 1.0) < 9.0)
        a = a + 1.0
        n = n + 1
        if (n > 100) exit
    end do
    if (n /= 3) error stop 2

    print *, n

contains

    real function total(v)
        real, intent(in) :: v(:)
        integer :: j
        total = 0.0
        do j = 1, size(v)
            total = total + v(j)
        end do
    end function

end program
