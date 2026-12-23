subroutine fill_1d(x, n)
    implicit none
    integer, intent(in) :: n
    real, intent(inout) :: x(64)
    integer :: i
    do i = 1, n
        x(i) = real(i) * 2.0
    end do
end subroutine fill_1d

subroutine fill_2d(y, n)
    implicit none
    integer, intent(in) :: n
    real, intent(inout) :: y(4, 4)
    integer :: i, j, k
    k = 0
    do j = 1, 4
        do i = 1, 4
            k = k + 1
            if (k > n) return
            y(i, j) = real(k) * 3.0
        end do
    end do
end subroutine fill_2d

real function sum_1d(x, n)
    implicit none
    integer, intent(in) :: n
    real, intent(in) :: x(64)
    integer :: i
    sum_1d = 0.0
    do i = 1, n
        sum_1d = sum_1d + x(i)
    end do
end function sum_1d

real function sum_2d(y, n)
    implicit none
    integer, intent(in) :: n
    real, intent(in) :: y(4, 4)
    integer :: i, j, k
    sum_2d = 0.0
    k = 0
    do j = 1, 4
        do i = 1, 4
            k = k + 1
            if (k > n) return
            sum_2d = sum_2d + y(i, j)
        end do
    end do
end function sum_2d

program legacy_array_sections_42
    implicit none
    real :: a(1), b(10)
    real, external :: sum_1d, sum_2d
    real :: s1, s2

    a = 0.0
    b = 0.0

    call fill_1d(a, 1)
    if (abs(a(1) - 2.0) > 1.0e-6) error stop 1

    call fill_2d(b, 10)
    if (abs(b(1) - 3.0) > 1.0e-6) error stop 2
    if (abs(b(10) - 30.0) > 1.0e-6) error stop 3

    s1 = sum_1d(a, 1)
    if (abs(s1 - 2.0) > 1.0e-6) error stop 4

    s2 = sum_2d(b, 10)
    if (abs(s2 - 165.0) > 1.0e-5) error stop 5

    call fill_1d(b(5:10), 6)
    if (abs(b(5) - 2.0) > 1.0e-6) error stop 6
    if (abs(b(10) - 12.0) > 1.0e-6) error stop 7
end program legacy_array_sections_42
