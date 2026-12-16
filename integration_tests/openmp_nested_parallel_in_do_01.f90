module openmp_nested_parallel_in_do_01_mod
    implicit none
contains
    ! A private variable of the omp do used in a nested parallel do
    subroutine do_private(n, m, x, y)
        integer, intent(in) :: n, m
        real(8), target, intent(in) :: x(m)
        real(8), intent(out) :: y(m, n)
        real(8), pointer :: p(:)
        real(8) :: k
        integer :: i, j
        p => x
        !$omp parallel
        !$omp do private(k)
        do i = 1, n
            k = 10.0d0*i
            !$omp parallel do
            do j = 1, m
                y(j, i) = p(j) + k
            end do
        end do
        !$omp end do
        !$omp end parallel
    end subroutine do_private

    ! A reduction variable of the omp do reduced again in a nested parallel do
    subroutine do_reduction(n, m, x, s)
        integer, intent(in) :: n, m
        real(8), target, intent(in) :: x(m)
        real(8), intent(out) :: s
        real(8), pointer :: p(:)
        integer :: i, j
        p => x
        s = 0
        !$omp parallel
        !$omp do reduction(+:s)
        do i = 1, n
            !$omp parallel do reduction(+:s)
            do j = 1, m
                s = s + p(j)*i
            end do
        end do
        !$omp end do
        !$omp end parallel
    end subroutine do_reduction

    ! A private variable of the omp do reduced in a nested parallel do and
    ! then added to the reduction variable of the omp do
    subroutine do_reduction_private(n, m, x, s)
        integer, intent(in) :: n, m
        real(8), target, intent(in) :: x(m)
        real(8), intent(out) :: s
        real(8), pointer :: p(:)
        real(8) :: t
        integer :: i, j
        p => x
        s = 0
        !$omp parallel
        !$omp do reduction(+:s) private(t)
        do i = 1, n
            t = 0
            !$omp parallel do reduction(+:t)
            do j = 1, m
                t = t + p(j)*i
            end do
            s = s + t
        end do
        !$omp end do
        !$omp end parallel
    end subroutine do_reduction_private

    ! A nested parallel do in a select case of the omp do
    subroutine do_select(n, m, x, y)
        integer, intent(in) :: n, m
        real(8), target, intent(in) :: x(m)
        real(8), intent(out) :: y(m, n)
        real(8), pointer :: p(:)
        integer :: i, j
        p => x
        !$omp parallel
        !$omp do
        do i = 1, n
            select case (mod(i, 2))
            case (0)
                !$omp parallel do
                do j = 1, m
                    y(j, i) = p(j) + i
                end do
            case default
                y(:, i) = -1
            end select
        end do
        !$omp end do
        !$omp end parallel
    end subroutine do_select
end module openmp_nested_parallel_in_do_01_mod

program openmp_nested_parallel_in_do_01
    use openmp_nested_parallel_in_do_01_mod, only: do_private, do_reduction, do_reduction_private, do_select
    implicit none
    integer, parameter :: n = 8, m = 50
    real(8) :: x(m), y(m, n), s
    integer :: i

    x = 2.0d0

    call do_private(n, m, x, y)
    print *, y(1, :)
    do i = 1, n
        if (any(y(:, i) /= 2.0d0 + 10.0d0*i)) error stop 1
    end do

    call do_reduction(n, m, x, s)
    print *, s
    if (s /= 2.0d0*m*(n*(n + 1)/2)) error stop 2

    call do_reduction_private(n, m, x, s)
    print *, s
    if (s /= 2.0d0*m*(n*(n + 1)/2)) error stop 3

    call do_select(n, m, x, y)
    print *, y(1, :)
    do i = 1, n
        if (mod(i, 2) == 0) then
            if (any(y(:, i) /= 2.0d0 + i)) error stop 4
        else
            if (any(y(:, i) /= -1.0d0)) error stop 5
        end if
    end do
end program openmp_nested_parallel_in_do_01
