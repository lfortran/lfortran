program openmp_array_constructor_01
    ! Array constructors and implied-do loops inside OpenMP parallel regions
    ! must use thread-private temporaries and fill indices, not shared host
    ! variables (#15347).
    implicit none

    call test_parallel_do()
    call test_parallel_default_none()
    call test_do_concurrent()
    call test_implied_do()
    call test_allocatable_ctor()
    print *, "ok"

contains

    subroutine test_parallel_do()
        integer, parameter :: n = 50000
        real, allocatable :: x(:), g(:, :)
        integer :: j, k

        allocate(x(n), g(8, n))
        do j = 1, n
            x(j) = real(j)
        end do
        g = 0.0

        !$omp parallel do num_threads(4)
        do j = 1, n
            g(:, j) = [x(j), 2*x(j), 3*x(j), 4*x(j), 5*x(j), 6*x(j), 7*x(j), 8*x(j)]
        end do
        !$omp end parallel do

        do j = 1, n
            do k = 1, 8
                if (g(k, j) /= k * x(j)) error stop 1
            end do
        end do
    end subroutine test_parallel_do

    subroutine test_parallel_default_none()
        integer, parameter :: n = 20000
        integer, allocatable :: arr(:, :)
        integer :: i, row, col, nrow, ncol, row_off, col_off

        allocate(arr(6, n))
        arr = 0

        !$omp parallel default(none) shared(arr) private(i, row, col, nrow, ncol, row_off, col_off) num_threads(4)
        !$omp do
        do i = 1, n
            row = i
            col = i + 1
            nrow = i + 2
            ncol = i + 3
            row_off = i + 4
            col_off = i + 5
            arr(:, i) = [row, col, nrow, ncol, row_off, col_off]
        end do
        !$omp end do
        !$omp end parallel

        do i = 1, n
            if (arr(1, i) /= i .or. arr(2, i) /= i + 1 .or. &
                arr(3, i) /= i + 2 .or. arr(4, i) /= i + 3 .or. &
                arr(5, i) /= i + 4 .or. arr(6, i) /= i + 5) error stop 2
        end do
    end subroutine test_parallel_default_none

    subroutine test_do_concurrent()
        integer, parameter :: n = 50000
        integer, allocatable :: arr(:, :)
        integer :: i

        allocate(arr(4, n))
        arr = 0
        do concurrent (i = 1:n)
            arr(:, i) = [i, 2*i, 3*i, 4*i]
        end do

        do i = 1, n
            if (arr(1, i) /= i .or. arr(2, i) /= 2*i .or. &
                arr(3, i) /= 3*i .or. arr(4, i) /= 4*i) error stop 3
        end do
    end subroutine test_do_concurrent

    subroutine test_implied_do()
        integer, parameter :: n = 20000
        integer, allocatable :: arr(:, :)
        integer :: i, k

        allocate(arr(4, n))
        arr = 0
        !$omp parallel do num_threads(4)
        do i = 1, n
            arr(:, i) = [(k * i, k = 1, 4)]
        end do
        !$omp end parallel do

        do i = 1, n
            do k = 1, 4
                if (arr(k, i) /= k * i) error stop 4
            end do
        end do
    end subroutine test_implied_do

    subroutine test_allocatable_ctor()
        integer, parameter :: n = 10000
        integer, allocatable :: res(:)
        integer :: i, k, m

        allocate(res(n))
        res = 0
        !$omp parallel do private(m) num_threads(4)
        do i = 1, n
            m = mod(i, 5) + 1
            res(i) = sum([(k + 1, k = 1, m)])
        end do
        !$omp end parallel do

        do i = 1, n
            m = mod(i, 5) + 1
            if (res(i) /= m * (m + 1) / 2 + m) error stop 5
        end do
    end subroutine test_allocatable_ctor

end program openmp_array_constructor_01
