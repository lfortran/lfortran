program arrays_141
    implicit none
    integer :: n(4), x(6), y(6), z(12, 2)
    integer, allocatable :: n_alloc(:), x_alloc(:)

    n = [1, 2, 3, 10]
    x = 0
    call fill_product(n, x)
    if (any(x /= [1, 2, 3, 4, 5, 6])) error stop 1

    y = 0
    call fill_sum(n, y)
    if (any(y /= [10, 20, 30, 40, 50, 60])) error stop 2

    z = 0
    call fill_scaled_2d(2, 2, n, z)
    if (any(z(:, 1) /= 7)) error stop 3
    if (any(z(:, 2) /= 9)) error stop 4

    allocate(n_alloc(4), x_alloc(6))
    n_alloc = [1, 2, 3, 10]
    x_alloc = 0
    call fill_product(n_alloc, x_alloc)
    if (any(x_alloc /= [1, 2, 3, 4, 5, 6])) error stop 5

contains

    subroutine fill_product(n, x)
        integer, intent(in) :: n(4)
        integer, intent(out) :: x(product(n(1:3)))
        integer :: i
        if (size(x) /= 6) error stop 10
        do i = 1, size(x)
            x(i) = i
        end do
    end subroutine

    subroutine fill_sum(n, y)
        integer, intent(in) :: n(4)
        integer, intent(out) :: y(sum(n(1:3)))
        integer :: i
        if (size(y) /= 6) error stop 11
        do i = 1, size(y)
            y(i) = 10 * i
        end do
    end subroutine

    subroutine fill_scaled_2d(cplex, nspden, n, z)
        integer, intent(in) :: cplex, nspden
        integer, intent(in) :: n(4)
        integer, intent(out) :: z(cplex * product(n(1:3)), nspden)
        if (size(z, 1) /= 12) error stop 12
        if (size(z, 2) /= 2) error stop 13
        z(:, 1) = 7
        z(:, 2) = 9
    end subroutine

end program
