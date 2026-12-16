module openmp_use_assoc_01_data
    implicit none
    type :: ctx_t
        integer :: factor
        integer :: out(8)
    end type
    integer :: g_sum = 0
    integer :: g_priv = 42
    integer :: g_fpriv = 7
    integer :: g_shared = 10
    integer :: g_renamed = 0
    type(ctx_t) :: g_ctx
end module

module openmp_use_assoc_01_worker
    use openmp_use_assoc_01_data, only: g_ctx, g_shared, g_sum
    implicit none
contains
    subroutine run_from_module()
        integer :: i
        g_ctx%factor = 3
        g_ctx%out = 0
        !$omp parallel default(none) shared(g_ctx, g_shared) private(i)
        !$omp do
        do i = 1, 8
            g_ctx%out(i) = i * g_ctx%factor + g_shared
        end do
        !$omp end do
        !$omp end parallel

        g_sum = 0
        !$omp parallel do default(none) shared(g_ctx) reduction(+:g_sum)
        do i = 1, 8
            g_sum = g_sum + g_ctx%out(i)
        end do
        !$omp end parallel do
    end subroutine
end module

program openmp_use_assoc_01
    use openmp_use_assoc_01_data, only: g_sum, g_priv, g_fpriv, g_shared, g_ctx, r_sum => g_renamed
    use openmp_use_assoc_01_worker, only: run_from_module
    implicit none
    integer :: i, total, nthreads

    ! 1. Use-associated scalar in reduction clause
    g_sum = 0
    !$omp parallel reduction(+:g_sum)
    g_sum = g_sum + 1
    !$omp end parallel
    if (g_sum < 1) error stop

    ! 2. Use-associated derived-type and scalar variables in shared clause with default(none)
    g_ctx%factor = 2
    g_ctx%out = 0
    !$omp parallel do default(none) shared(g_ctx, g_shared) private(i)
    do i = 1, 8
        g_ctx%out(i) = i * g_ctx%factor + g_shared
    end do
    !$omp end parallel do
    if (any(g_ctx%out /= [12, 14, 16, 18, 20, 22, 24, 26])) error stop

    ! 3. Use-associated scalars in private and firstprivate clauses
    total = 0
    nthreads = 0
    !$omp parallel default(none) private(g_priv) firstprivate(g_fpriv) reduction(+:total, nthreads)
    g_priv = 3
    g_fpriv = g_fpriv + g_priv
    total = total + g_fpriv
    nthreads = nthreads + 1
    !$omp end parallel
    if (nthreads < 1 .or. total /= 10 * nthreads) error stop
    !$ if (g_priv /= 42) error stop
    !$ if (g_fpriv /= 7) error stop

    ! 4. Renamed use-associated scalar in reduction clause
    r_sum = 0
    !$omp parallel do reduction(+:r_sum)
    do i = 1, 10
        r_sum = r_sum + i
    end do
    !$omp end parallel do
    if (r_sum /= 55) error stop

    ! 5. Module-level use-associated derived-type and scalar variables inside a module subroutine
    call run_from_module()
    if (any(g_ctx%out /= [13, 16, 19, 22, 25, 28, 31, 34])) error stop
    if (g_sum /= 188) error stop

    print *, "ok"
end program
