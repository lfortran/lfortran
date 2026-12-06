program arrays_reshape_66
    implicit none
    integer :: rs(4)
    real(8) :: mat(4, 2)

    rs = [1, 2, 3, 4]
    call check_reversed(rs(4:1:-1))

    mat(:, 1) = [0.73d0, 0.11d0, 0.49d0, -0.2d0]
    mat(:, 2) = [0.43d0, 0.92d0, 0.21d0, 0.44d0]
    call check_row(mat(1, :), [0.73d0, 0.43d0])
    call check_row(mat(2, :), [0.11d0, 0.92d0])
    call check_row(mat(3, :), [0.49d0, 0.21d0])
    print *, "ok"
contains
    subroutine check_reversed(src)
        integer, intent(in) :: src(:)
        integer :: r(2, 2)
        r = reshape(src, [2, 2])
        if (any(r /= reshape([4, 3, 2, 1], [2, 2]))) error stop 1
    end subroutine

    subroutine check_row(x, expected)
        real(8), intent(in) :: x(:), expected(2)
        real(8), allocatable :: r(:,:)
        allocate(r(1, size(x)))
        r = reshape(x, [1, size(x)])
        if (any(abs(r(1, :) - expected) > 1.0d-14)) error stop 2
    end subroutine
end program
