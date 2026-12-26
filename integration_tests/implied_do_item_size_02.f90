! SIZE of an array constructor with an implied DO that has array items
program implied_do_item_size_02
    implicit none
    integer :: a(3) = [10, 20, 30], i, j
    integer, allocatable :: b(:)
    integer, parameter :: c(4) = [1, 2, 3, 4]
    integer :: d(size([(c(i:), i = 1, 4)]))

    if (size(d) /= 10) error stop
    if (size([(i, a, i = 1, 2)]) /= 8) error stop
    if (size([(i, a(i:), i = 1, 3)]) /= 9) error stop
    if (size([(i, a(1:i), 0, i = 1, 3)]) /= 12) error stop
    if (size([((a(j:), j = 1, i), i = 1, 3)]) /= 14) error stop
    if (size([(a(i:i-2), i = 1, 3)]) /= 0) error stop
    if (size([(i, a(i:), i = 3, 1)]) /= 0) error stop
    b = [(i, a, i = 1, 2)]
    if (size(b) /= 8) error stop
    if (any(b /= [1, 10, 20, 30, 2, 10, 20, 30])) error stop

    call check(3, a)
    call check(1, a)
    call check(0, a)
contains
    subroutine check(n, x)
        integer, intent(in) :: n, x(:)
        integer :: k
        integer :: y(size([(x(k:n), k = 1, n)])), z(size([(k, x(1:n), k = 1, 2)]))
        if (size(y) /= n*(n + 1)/2) error stop
        if (size(z) /= 2*(n + 1)) error stop
        y = [(x(k:n), k = 1, n)]
        z = [(k, x(1:n), k = 1, 2)]
        if (sum(y) /= sum([(k*x(k), k = 1, n)])) error stop
        if (sum(z) /= 3 + 2*sum(x(1:n))) error stop
    end subroutine
end program
