program vector_subscript_08
    ! Reductions of a selection whose vector subscript is a section
    implicit none
    type :: t
        integer, allocatable :: idx(:), m(:, :)
        real(8) :: a(6) = [1, 2, 4, 8, 16, 32]
    end type
    type(t) :: x
    real(8) :: s
    integer :: n, k
    allocate(x%idx(-1:4), x%m(3, 2))
    x%idx = [6, 2, 4, 2, 1, 3]
    x%m = reshape([1, 2, 3, 6, 5, 4], [3, 2])
    do n = -2, 4
        s = 0
        do k = -1, n
            s = s + x%a(x%idx(k))
        end do
        if (sum(x%a(x%idx(:n))) /= s) error stop 1
        s = min(max(sum(x%a(x%idx(:n))), 3d0), 40d0) - s
        if (n == -2 .and. s /= 3) error stop 2
        if (n == 0 .and. s /= 34 - 34) error stop 3
        if (n == 4 .and. s /= 40 - 49) error stop 4
    end do
    if (sum(x%a(x%idx(4:-1:-2))) /= 4 + 2 + 2) error stop 5
    if (maxval(x%a(x%m(2, :))) /= 16) error stop 6
    k = count(x%a(x%m(:, 2)) > 8)
    if (k /= 2) error stop 7
    if (.not. all(x%a(x%idx(0:2)) <= 8)) error stop 8
    ! The result is assigned to an element of the subscript
    x%idx(1) = sum(x%idx(x%idx(2:3)))
    if (x%idx(1) /= 2 + 4) error stop 9
    x%idx(1) = sum(x%idx(x%idx(2:3)))
    if (x%idx(1) /= 2 + 6) error stop 10
    print *, "ok"
end program
