program openmp_proc_bind_clause_02
    ! Each proc_bind policy reaches the flags argument of GOMP_parallel
    implicit none
    integer :: n, i

    n = 0
    !$omp parallel num_threads(2)
    !$omp single
    n = n + 1
    !$omp end single
    !$omp end parallel

    !$omp parallel num_threads(2) proc_bind(primary)
    !$omp single
    n = n + 10
    !$omp end single
    !$omp end parallel

    !$omp parallel num_threads(2) proc_bind(close)
    !$omp single
    n = n + 100
    !$omp end single
    !$omp end parallel

    !$omp parallel num_threads(2) proc_bind(spread)
    !$omp single
    n = n + 1000
    !$omp end single
    !$omp end parallel

    !$omp parallel do num_threads(2) proc_bind(spread)
    do i = 1, 4
        !$omp atomic
        n = n + 10000
    end do
    !$omp end parallel do

    if (n /= 41111) error stop 1
    print *, n
end program openmp_proc_bind_clause_02
