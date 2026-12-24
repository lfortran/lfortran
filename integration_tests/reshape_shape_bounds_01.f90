! reshape with a shape= array whose lower bound is not one
program reshape_shape_bounds_01
    implicit none
    integer, allocatable :: s(:), r(:, :)
    integer :: extents(0:1), negative(-1:0)
    extents = [3, 2]
    negative = [2, 3]
    allocate(s(6), r(3, 2))
    s = [1, 2, 3, 4, 5, 6]
    r = reshape(s, extents)
    call check(r, [3, 2], [1, 2, 3, 4, 5, 6])
    call check(reshape(s, extents), [3, 2], [1, 2, 3, 4, 5, 6])
    call check(reshape(s, negative), [2, 3], [1, 2, 3, 4, 5, 6])
    call check(reshape(s, extents, order=[2, 1]), [3, 2], [1, 3, 5, 2, 4, 6])
    call check(reshape(s(1:2), extents, pad=[7, 8, 9]), [3, 2], [1, 2, 7, 8, 9, 7])
contains
    subroutine check(a, extents, expected)
        integer, intent(in) :: a(:, :), extents(2), expected(:)
        integer :: i, j
        if (any(shape(a) /= extents)) error stop
        do j = 1, extents(2)
            do i = 1, extents(1)
                if (a(i, j) /= expected((j - 1)*extents(1) + i)) error stop
            end do
        end do
    end subroutine
end program
