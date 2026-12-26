program allocate_source_partial_shape_01
    ! SOURCE= and MOLD= expressions of which only some extents are known at
    ! compile time
    implicit none
    type :: grid
        real :: b(3, 3) = 0
        real, allocatable :: c(:, :)
    end type
    type(grid) :: g
    real :: a(3, 3), l(3, 2)
    real, allocatable :: x(:, :), y(:, :), z(:, :), m(:, :)
    integer, allocatable :: k(:, :)
    integer :: i, n, ierr

    a = 0
    do i = 1, 3
        a(i, i) = real(i)
        g%b(i, i) = 2.0*real(i)
    end do
    l(:, 1) = [1.0, 2.0, 3.0]
    l(:, 2) = 4.0
    n = 2

    ! known first extent
    allocate(x, source=2*matmul(a, l(:, 1:n)))
    if (any(shape(x) /= [3, 2])) error stop 1
    if (any(x /= reshape([2.0, 8.0, 18.0, 8.0, 16.0, 24.0], [3, 2]))) error stop 2
    if (any(lbound(x) /= 1)) error stop 3

    allocate(g%c, source=matmul(transpose(g%b), x)/2.0)
    if (any(shape(g%c) /= [3, 2])) error stop 4
    if (any(g%c /= reshape([2.0, 16.0, 54.0, 8.0, 32.0, 72.0], [3, 2]))) error stop 5

    ! known last extent
    allocate(y, source=1.0 + matmul(transpose(x(:, 1:n)), a))
    if (any(shape(y) /= [2, 3])) error stop 6
    if (any(y /= reshape([3.0, 9.0, 17.0, 33.0, 55.0, 73.0], [2, 3]))) error stop 7

    allocate(z, source=matmul(a, l(:, n:n))*0.5, stat=ierr)
    if (ierr /= 0) error stop 8
    if (any(shape(z) /= [3, 1])) error stop 9
    if (any(z(:, 1) /= [2.0, 4.0, 6.0])) error stop 10

    allocate(m, mold=2*matmul(a, l(:, 1:n)))
    if (any(shape(m) /= [3, 2])) error stop 11

    n = 0
    allocate(k, source=2*matmul(int(a), int(l(:, 1:n))))
    if (any(shape(k) /= [3, 0])) error stop 12
    print *, "ok"
end program
