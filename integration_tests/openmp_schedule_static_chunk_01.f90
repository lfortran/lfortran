! schedule(static, chunk) deals chunks of `chunk` iterations to the threads
! in round-robin order (OpenMP 5.2, 11.5.3)
program openmp_schedule_static_chunk_01
    use omp_lib, only: omp_get_thread_num, omp_get_num_threads
    implicit none
    integer, parameter :: n = 23
    integer :: owner(n), nthr, i, chunk

    ! Combined parallel do, chunk size 1
    owner = -1
    nthr = 0
    !$omp parallel do private(i) schedule(static, 1) shared(owner, nthr) num_threads(4)
    do i = 1, 8
        owner(i) = omp_get_thread_num()
        if (i == 1) nthr = omp_get_num_threads()
    end do
    !$omp end parallel do
    call check(owner, 8, 1, nthr)

    ! Combined parallel do, chunk size 2, iterations not a multiple of
    ! chunk * threads
    owner = -1
    nthr = 0
    !$omp parallel do private(i) schedule(static, 2) shared(owner, nthr) num_threads(4)
    do i = 1, n
        owner(i) = omp_get_thread_num()
        if (i == 1) nthr = omp_get_num_threads()
    end do
    !$omp end parallel do
    call check(owner, n, 2, nthr)

    ! Worksharing do inside a parallel region, chunk size from a variable,
    ! and a lower bound other than 1
    owner = -1
    nthr = 0
    chunk = 3
    !$omp parallel private(i) shared(owner, nthr, chunk) num_threads(4)
    !$omp single
    nthr = omp_get_num_threads()
    !$omp end single
    !$omp do schedule(static, chunk)
    do i = 11, n + 10
        owner(i - 10) = omp_get_thread_num()
    end do
    !$omp end do
    !$omp end parallel
    call check(owner, n, 3, nthr)

    ! Chunk larger than the iteration count: everything goes to thread 0
    owner = -1
    nthr = 0
    !$omp parallel do private(i) schedule(static, 100) shared(owner, nthr) num_threads(4)
    do i = 1, n
        owner(i) = omp_get_thread_num()
        if (i == 1) nthr = omp_get_num_threads()
    end do
    !$omp end parallel do
    call check(owner, n, 100, nthr)

    print *, "ok"

contains

    subroutine check(owner, m, chunk, nthr)
        integer, intent(in) :: owner(:), m, chunk, nthr
        integer :: k
        print '(a,i0,a,i0,a,*(i2))', 'chunk ', chunk, ' threads ', nthr, &
            ' owner:', owner(1:m)
        if (nthr < 1) error stop 1
        do k = 1, m
            if (owner(k) /= mod((k - 1) / chunk, nthr)) error stop 2
        end do
    end subroutine check

end program openmp_schedule_static_chunk_01
