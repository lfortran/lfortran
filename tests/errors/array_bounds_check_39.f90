program array_bounds_check_39
    implicit none
    integer, parameter :: m(2, 2) = reshape([1, 2, 3, 4], [2, 2])
    call s()
contains
    subroutine s()
        integer :: i, j
        ! m(3, 1) is outside dimension 1 of m, although its position in
        ! array element order is that of m(1, 2)
        integer :: x(size([((j, j = 1, m(i, 1)), i = 1, 3)]))
        print *, size(x)
    end subroutine
end program
