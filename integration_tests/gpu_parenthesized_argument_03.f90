module gpu_parenthesized_argument_03_m
    ! Arguments passed by value in a loop that can run on a GPU, where a
    ! temporary array needs a constant size: a variable that nothing can change
    ! during the call is passed as it is, and any other variable is copied.
    implicit none
    type :: point_t
        integer :: k = 0
        integer :: z(3) = 0
    end type
contains
    pure subroutine total(a, n, b)
        integer, intent(in) :: n
        integer, intent(in) :: a(n)
        integer, intent(out) :: b
        b = sum(a)
    end subroutine

    pure subroutine of_points(a, b)
        type(point_t), intent(in) :: a(2)
        integer, intent(out) :: b
        b = a(1)%k + a(2)%z(2)
    end subroutine

    pure subroutine add_first(a, b)
        integer, intent(in) :: a(3)
        integer, intent(inout) :: b(3)
        integer :: j
        do j = 1, 3
            b(j) = b(j) + a(1)
        end do
    end subroutine

    pure subroutine follow(a, b)
        type(point_t), intent(in) :: a(2)
        type(point_t), intent(inout) :: b(2)
        b(1)%k = -1
        b(2)%k = a(1)%k + 1
    end subroutine

    pure subroutine add(a, b)
        integer, intent(in) :: a
        integer, intent(inout) :: b(:)
        integer :: j
        do j = 1, size(b)
            b(j) = b(j) + a
        end do
    end subroutine

    pure subroutine add_next(a, b)
        integer, value :: a
        integer, intent(inout) :: b(:)
        integer :: j
        do j = 1, size(b)
            b(j) = b(j) + a
            a = a + 1
        end do
    end subroutine
end module

program gpu_parenthesized_argument_03
    use gpu_parenthesized_argument_03_m
    implicit none
    integer, parameter :: n = 32
    integer :: i, k, a(3, n), c(n), d(n), e(n), x(3, 2, n), y(3, 2, n)
    type(point_t) :: p(2, n)

    do i = 1, n
        a(:, i) = i
        p(1, i)%k = i
        p(2, i)%z = 2*i
    end do

    do concurrent (i = 1:n)
        call total((a(1:mod(i, 3) + 1, i)), mod(i, 3) + 1, c(i))
        call of_points((p(:, i)), d(i))
    end do
    do i = 1, n
        if (c(i) /= i*(mod(i, 3) + 1)) error stop 1
        if (d(i) /= 3*i) error stop 2
    end do

    ! `b(1)` is `a(1)`, whose old value the other elements get
    do concurrent (i = 1:n)
        call add_first((a(:, i)), a(:, i))
        e(i) = a(1, i)
    end do
    do i = 1, n
        if (any(a(:, i) /= 2*i)) error stop 3
        if (e(i) /= 2*i) error stop 4
    end do

    do concurrent (i = 1:n)
        call follow((p(:, i)), p(:, i))
    end do
    do i = 1, n
        if (p(2, i)%k /= i + 1) error stop 9
    end do

    ! Calls in a loop of the kernel, which may be inlined
    x = 1
    y = 1
    c = [(i, i = 1, n)]
    do concurrent (i = 1:n)
        do k = 1, 2
            call add((x(1, k, i)), x(:, k, i))
            call add(y(1, k, i) + 0, y(:, k, i))
        end do
    end do
    if (any(x /= 2)) error stop 5
    if (any(y /= 2)) error stop 6
    do concurrent (i = 1:n)
        do k = 1, 2
            call add_next(c(i), x(:, k, i))
        end do
    end do
    do i = 1, n
        if (c(i) /= i) error stop 7
        if (any(x(:, 2, i) /= [2, 3, 4] + i)) error stop 8
    end do
    print *, "ok"
end program
