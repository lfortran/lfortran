program arrays_elemental_cpp_01
    implicit none
    real :: x(3), y(3)
    integer :: i
    do i = 1, 3
        x(i) = -i
    end do

    y = sin(x)
    do i = 1, 3
        if (abs(y(i) - sin(x(i))) > 1e-6) error stop
    end do

    y = abs(x)
    do i = 1, 3
        if (abs(y(i) - i) > 1e-6) error stop
    end do

    y = sin(x) + cos(x)
    do i = 1, 3
        if (abs(y(i) - (sin(x(i)) + cos(x(i)))) > 1e-6) error stop
    end do
end program
