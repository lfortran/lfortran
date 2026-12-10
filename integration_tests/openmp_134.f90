program openmp_134
    use omp_lib
    implicit none
    integer :: i, s, nt, chunk, observed_threads
    integer(8) :: nt8, chunk8
    integer, allocatable :: nt_alloc, chunk_alloc
    integer(8), allocatable :: nt8_alloc, chunk8_alloc
    integer :: a(20)

    nt = 2
    chunk = 2
    nt8 = 2_8
    chunk8 = 3_8

    ! 1. parallel with variable num_threads
    observed_threads = 0
    !$omp parallel num_threads(nt) shared(observed_threads)
    !$omp single
    observed_threads = omp_get_num_threads()
    !$omp end single
    !$omp end parallel
    if (observed_threads /= 2) error stop 1

    ! 2. parallel do with variable num_threads
    s = 0
    !$omp parallel do num_threads(nt) reduction(+:s)
    do i = 1, 10
        s = s + i
    end do
    !$omp end parallel do
    if (s /= 55) error stop 2

    ! 3. parallel do with parenthesized literal num_threads
    s = 0
    !$omp parallel do num_threads((2)) reduction(+:s)
    do i = 1, 10
        s = s + i
    end do
    !$omp end parallel do
    if (s /= 55) error stop 3

    ! 4. parallel do with arithmetic expression and integer(8) num_threads
    s = 0
    !$omp parallel do num_threads(nt + 1) reduction(+:s)
    do i = 1, 10
        s = s + i
    end do
    !$omp end parallel do
    if (s /= 55) error stop 4

    observed_threads = 0
    !$omp parallel num_threads(nt8) shared(observed_threads)
    !$omp single
    observed_threads = omp_get_num_threads()
    !$omp end single
    !$omp end parallel
    if (observed_threads /= 2) error stop 5

    ! 5. parallel do with schedule(static, chunk) variable
    s = 0
    !$omp parallel do schedule(static, chunk) reduction(+:s)
    do i = 1, 10
        s = s + i
    end do
    !$omp end parallel do
    if (s /= 55) error stop 6

    ! 6. parallel do with schedule(dynamic, expr) arithmetic expression
    s = 0
    !$omp parallel do schedule(dynamic, chunk + 1) reduction(+:s)
    do i = 1, 20
        s = s + i
    end do
    !$omp end parallel do
    if (s /= 210) error stop 7

    ! 7. parallel do with schedule(guided, chunk8) integer(8) variable
    s = 0
    !$omp parallel do schedule(guided, chunk8) reduction(+:s)
    do i = 1, 20
        s = s + i
    end do
    !$omp end parallel do
    if (s /= 210) error stop 8

    ! 8. Combined num_threads(expr), schedule(static, expr), and default(none)
    a = 0
    !$omp parallel do default(none) private(i) shared(a, chunk) num_threads(nt) schedule(static, chunk)
    do i = 1, 20
        a(i) = i * 2
    end do
    !$omp end parallel do
    if (sum(a) /= 420) error stop 9

    ! 9. Separate parallel and do with variable num_threads and schedule chunk
    a = 0
    !$omp parallel num_threads(nt) default(none) shared(a, chunk) private(i)
    !$omp do schedule(dynamic, chunk)
    do i = 1, 20
        a(i) = i * 3
    end do
    !$omp end do
    !$omp end parallel
    if (sum(a) /= 630) error stop 10

    ! 10. Nested parallel with variable num_threads
    observed_threads = 0
    !$omp parallel num_threads(1) shared(observed_threads, nt)
    !$omp parallel num_threads(nt) shared(observed_threads)
    !$omp single
    observed_threads = omp_get_num_threads()
    !$omp end single
    !$omp end parallel
    !$omp end parallel
    if (observed_threads /= 2) error stop 11

    ! 11. Allocatable scalar integers in num_threads and schedule
    allocate(nt_alloc, chunk_alloc, nt8_alloc, chunk8_alloc)
    nt_alloc = 2
    chunk_alloc = 2
    nt8_alloc = 2_8
    chunk8_alloc = 3_8
    s = 0
    !$omp parallel do num_threads(nt_alloc) schedule(static, chunk_alloc) reduction(+:s)
    do i = 1, 10
        s = s + i
    end do
    !$omp end parallel do
    if (s /= 55) error stop 12

    s = 0
    !$omp parallel do num_threads(nt8_alloc) schedule(dynamic, chunk8_alloc) reduction(+:s)
    do i = 1, 20
        s = s + i
    end do
    !$omp end parallel do
    if (s /= 210) error stop 13
    deallocate(nt_alloc, chunk_alloc, nt8_alloc, chunk8_alloc)

    print *, "ok"
end program openmp_134
