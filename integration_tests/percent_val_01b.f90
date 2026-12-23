subroutine by_value_types(i, l, r, d, b)
    implicit none
    integer, value :: i
    integer(8), value :: l
    real, value :: r
    double precision, value :: d
    logical, value :: b
    if (i /= 7) error stop
    if (l /= 8) error stop
    if (abs(r - 1.5) > 1e-6) error stop
    if (abs(d - 2.5d0) > 1d-12) error stop
    if (.not. b) error stop
    i = 0
end subroutine

integer function by_value_sum(a, b, c)
    implicit none
    integer, value :: a, b
    integer :: c
    by_value_sum = a + b + c
    a = 0
    b = 0
end function

subroutine fill_external(a, m, n, scale)
    implicit none
    integer :: m, n, scale, a(m, n), i, j
    do j = 1, n
        do i = 1, m
            a(i, j) = i*scale + j
        end do
    end do
end subroutine
