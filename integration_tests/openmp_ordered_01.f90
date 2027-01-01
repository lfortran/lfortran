program openmp_ordered_01
    implicit none
    integer, parameter :: n = 32
    integer :: i, idx, out(n), acc

    ! 1. !$omp do ordered (default static schedule)
    idx = 0
    out = 0
    !$omp parallel default(shared) private(i) num_threads(4)
    !$omp do ordered
    do i = 1, n
        !$omp ordered
        idx = idx + 1
        out(idx) = i
        !$omp end ordered
    end do
    !$omp end do
    !$omp end parallel
    if (idx /= n) error stop 1
    do i = 1, n
        if (out(i) /= i) error stop 2
    end do

    ! 2. !$omp do ordered schedule(dynamic)
    idx = 0
    out = 0
    !$omp parallel default(shared) private(i) num_threads(4)
    !$omp do ordered schedule(dynamic)
    do i = 1, n
        !$omp ordered
        idx = idx + 1
        out(idx) = i
        !$omp end ordered
    end do
    !$omp end do
    !$omp end parallel
    if (idx /= n) error stop 3
    do i = 1, n
        if (out(i) /= i) error stop 4
    end do

    ! 3. !$omp do ordered schedule(dynamic, 3)
    idx = 0
    out = 0
    !$omp parallel default(shared) private(i) num_threads(4)
    !$omp do ordered schedule(dynamic, 3)
    do i = 1, n
        !$omp ordered
        idx = idx + 1
        out(idx) = i
        !$omp end ordered
    end do
    !$omp end do
    !$omp end parallel
    if (idx /= n) error stop 5
    do i = 1, n
        if (out(i) /= i) error stop 6
    end do

    ! 4. !$omp do ordered schedule(static, 2)
    idx = 0
    out = 0
    !$omp parallel default(shared) private(i) num_threads(4)
    !$omp do ordered schedule(static, 2)
    do i = 1, n
        !$omp ordered
        idx = idx + 1
        out(idx) = i
        !$omp end ordered
    end do
    !$omp end do
    !$omp end parallel
    if (idx /= n) error stop 7
    do i = 1, n
        if (out(i) /= i) error stop 8
    end do

    ! 5. !$omp do ordered schedule(guided)
    idx = 0
    out = 0
    !$omp parallel default(shared) private(i) num_threads(4)
    !$omp do ordered schedule(guided)
    do i = 1, n
        !$omp ordered
        idx = idx + 1
        out(idx) = i
        !$omp end ordered
    end do
    !$omp end do
    !$omp end parallel
    if (idx /= n) error stop 9
    do i = 1, n
        if (out(i) /= i) error stop 10
    end do

    ! 6. !$omp parallel do ordered
    idx = 0
    out = 0
    !$omp parallel do ordered num_threads(4)
    do i = 1, n
        !$omp ordered
        idx = idx + 1
        out(idx) = i
        !$omp end ordered
    end do
    !$omp end parallel do
    if (idx /= n) error stop 11
    do i = 1, n
        if (out(i) /= i) error stop 12
    end do

    ! 7. !$omp parallel do ordered schedule(dynamic) with non-commutative recurrence
    acc = 1
    !$omp parallel do ordered schedule(dynamic) num_threads(4)
    do i = 1, 10
        !$omp ordered threads
        acc = acc * 2 + i
        !$omp endordered
    end do
    !$omp end parallel do
    ! Expected: start=1 -> 3, 8, 19, 42, 89, 184, 375, 758, 1525, 3060
    if (acc /= 3060) error stop 13

    ! 8. Non-unit stride and conditional ordered region
    idx = 0
    out = 0
    !$omp parallel do ordered schedule(dynamic) num_threads(4)
    do i = 2, n, 2
        if (mod(i, 4) == 0) then
            !$omp ordered
            idx = idx + 1
            out(idx) = i
            !$omp end ordered
        end if
    end do
    !$omp end parallel do
    if (idx /= n / 4) error stop 14
    do i = 1, n / 4
        if (out(i) /= i * 4) error stop 15
    end do

    print *, "ok"
end program openmp_ordered_01
