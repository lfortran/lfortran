module openmp_130_mod
    implicit none
contains
    subroutine inner_set(x)
        integer, intent(out) :: x
        x = 1
    end subroutine

    subroutine orphaned_barrier_call(x)
        integer, intent(out) :: x
        !$omp barrier
        call inner_set(x)
    end subroutine

    subroutine orphaned_barrier_parallel(buf, n)
        use omp_lib
        integer, intent(inout) :: buf(:)
        integer, intent(in) :: n
        integer :: tid, partner
        tid = omp_get_thread_num() + 1
        if (tid <= n) then
            buf(tid) = 100 + tid
        end if
        !$omp barrier
        if (tid <= n) then
            partner = mod(tid, n) + 1
            if (buf(partner) /= 100 + partner) error stop
        end if
    end subroutine

    subroutine orphaned_barrier_in_if(x, flag)
        integer, intent(inout) :: x
        logical, intent(in) :: flag
        if (flag) then
            x = x + 10
            !$omp barrier
            x = x + 20
        end if
    end subroutine

    subroutine orphaned_taskwait(x)
        integer, intent(out) :: x
        !$omp taskwait
        x = 42
    end subroutine
end module

program openmp_130
    use omp_lib
    use openmp_130_mod
    implicit none
    integer :: x, nthreads
    integer, allocatable :: buf(:)

    ! 1. Orphaned barrier followed by a subroutine call
    x = 0
    call orphaned_barrier_call(x)
    if (x /= 1) error stop

    ! 2. Orphaned barrier called inside a parallel region
    nthreads = 4
    call omp_set_num_threads(nthreads)
    allocate(buf(nthreads))
    buf = -1
    !$omp parallel
    call orphaned_barrier_parallel(buf, nthreads)
    !$omp end parallel
    if (any(buf /= [101, 102, 103, 104])) error stop

    ! 3. Orphaned barrier inside an IF block
    x = 5
    call orphaned_barrier_in_if(x, .true.)
    if (x /= 35) error stop

    ! 4. Barrier inside an IF block inside a parallel region
    buf = 0
    !$omp parallel
    if (.true.) then
        buf(omp_get_thread_num() + 1) = 7
        !$omp barrier
        if (buf(1) /= 7) error stop
    end if
    !$omp end parallel

    ! 5. Orphaned taskwait followed by a statement
    x = 0
    call orphaned_taskwait(x)
    if (x /= 42) error stop

    print *, "ok"
end program
