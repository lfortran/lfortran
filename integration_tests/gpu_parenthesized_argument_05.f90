! A pure function called in a DO CONCURRENT loop changes its VALUE dummy argument, an
! array of rank two or three, or with a lower bound
module gpu_parenthesized_argument_05_mod
    implicit none
contains
    pure real function column_sum(a, j) result(r)
        real, value :: a(:, :)
        integer, intent(in) :: j
        integer :: k
        do k = 1, 3
            a(k, j) = a(k, j) + 1
        end do
        r = 0
        do k = 1, 3
            r = r + a(k, j)
        end do
    end function
    pure integer function last(a, j) result(r)
        integer, value :: a(:, :, :)
        integer, intent(in) :: j
        a(2, 3, j) = a(2, 3, j) + a(1, 2, j)
        r = a(2, 3, j)
    end function
    pure integer function doubled(a, j) result(r)
        integer, value :: a(0:)
        integer, intent(in) :: j
        integer :: k
        do k = 0, ubound(a, 1)
            a(k) = 2 * a(k)
        end do
        r = 0
        do k = 0, ubound(a, 1)
            r = r + a(k)
        end do
    end function
    pure subroutine double(a, r)
        integer, intent(inout) :: a(0:)
        integer, intent(out) :: r
        integer :: k
        do k = 0, ubound(a, 1)
            a(k) = 2 * a(k)
        end do
        r = 0
        do k = 0, ubound(a, 1)
            r = r + a(k)
        end do
    end subroutine
    subroutine run_bounds(c, d, x, n)
        integer, intent(in) :: n
        integer, intent(out) :: c(:), d(:)
        integer, intent(inout) :: x(:, :)
        integer :: j
        do concurrent (j = 1:n)
            c(j) = doubled(x(:, j), j)
        end do
        do concurrent (j = 1:n)
            call double(x(:, j), d(j))
        end do
    end subroutine
    subroutine run(x, i, a, b, n)
        integer, intent(in) :: n
        real, intent(out) :: x(:)
        integer, intent(out) :: i(:)
        real, intent(in) :: a(:, :)
        integer, intent(in) :: b(:, :, :)
        integer :: j
        do concurrent (j = 1:n)
            x(j) = column_sum(a, j)
            i(j) = last(b, j)
        end do
    end subroutine
end module

program gpu_parenthesized_argument_05
    use gpu_parenthesized_argument_05_mod
    implicit none
    real :: x(4), a(3, 4)
    integer :: i(4), b(2, 3, 4), j, k, l
    integer :: c(3), d(3), y(2, 3)
    do j = 1, 4
        do k = 1, 3
            a(k, j) = 10*j + k
            do l = 1, 2
                b(l, k, j) = 100*l + 10*k + j
            end do
        end do
    end do
    call run(x, i, a, b, 4)
    if (any(nint(x) /= [39, 69, 99, 129])) error stop 1
    if (any(i /= [352, 354, 356, 358])) error stop 2
    if (nint(sum(a)) /= 324) error stop 3
    if (b(2, 3, 1) /= 231 .or. b(2, 3, 4) /= 234) error stop 4
    y = reshape([1, 2, 3, 4, 5, 6], [2, 3])
    call run_bounds(c, d, y, 3)
    if (any(c /= [6, 14, 22]) .or. any(d /= c)) error stop 5
    if (sum(y) /= 42) error stop 6
end program
