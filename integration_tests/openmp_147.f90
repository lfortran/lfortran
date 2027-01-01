program openmp_147
    use, intrinsic :: omp_lib, only: omp_get_max_threads
    implicit none
    integer :: max_t, seen

    max_t = omp_get_max_threads()
    if (max_t < 1) error stop 1

    call check_whole_use()
    call check_block_use(seen)
    if (seen < 1) error stop 2

    print *, "ok"
contains
    subroutine check_whole_use()
        use, intrinsic :: omp_lib
        integer :: nt, tid
        nt = 0
        tid = -1
        !$omp parallel num_threads(1) shared(nt, tid)
        nt = omp_get_num_threads()
        tid = omp_get_thread_num()
        !$omp end parallel
        if (nt /= 1) error stop 3
        if (tid /= 0) error stop 4
        if (omp_sched_static /= 1) error stop 5
    end subroutine check_whole_use

    subroutine check_block_use(n)
        integer, intent(out) :: n
        block
            use, intrinsic :: omp_lib, only: omp_get_max_threads
            n = omp_get_max_threads()
        end block
    end subroutine check_block_use
end program openmp_147
