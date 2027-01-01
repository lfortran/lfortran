subroutine set_without_external(val, got)
    implicit none
    integer, intent(in) :: val
    integer, intent(out) :: got
    integer, external :: omp_get_max_active_levels
    !$omp parallel num_threads(1) shared(got)
    call omp_set_max_active_levels(val)
    got = omp_get_max_active_levels()
    !$omp end parallel
end subroutine set_without_external

program openmp_external_runtime_01
    implicit none
    external :: omp_set_max_active_levels
    integer, external :: omp_get_max_active_levels
    integer, external :: omp_get_thread_num
    integer :: n, tid, got

    call omp_set_max_active_levels(3)
    n = omp_get_max_active_levels()
    if (n /= 3) error stop 1

    n = -1
    tid = -1
    !$omp parallel num_threads(1) shared(n, tid)
    call omp_set_max_active_levels(4)
    n = omp_get_max_active_levels()
    !$omp single
    tid = omp_get_thread_num()
    !$omp end single
    !$omp end parallel
    if (n /= 4) error stop 2
    if (tid /= 0) error stop 3

    n = -1
    !$omp parallel num_threads(1) shared(n)
    !$omp single
    !$omp task shared(n)
    call omp_set_max_active_levels(5)
    n = omp_get_max_active_levels()
    !$omp end task
    !$omp end single
    !$omp end parallel
    if (n /= 5) error stop 4

    got = -1
    call set_without_external(2, got)
    if (got /= 2) error stop 5

    print *, "ok"
end program openmp_external_runtime_01
