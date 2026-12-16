program openmp_144
    implicit none
    integer :: i, j, s

    ! 1. !$omp parallel + !$omp do with named DO loop and cycle
    s = 0
    !$omp parallel default(none) private(i) reduction(+:s)
    !$omp do
    pairs_do: do i = 1, 10
        if (mod(i, 2) == 0) cycle pairs_do
        s = s + i
    end do pairs_do
    !$omp end do
    !$omp end parallel
    if (s /= 25) error stop

    ! 2. !$omp parallel do with named DO loop and cycle
    s = 0
    !$omp parallel do default(none) private(i) reduction(+:s)
    pairs_pdo: do i = 1, 10
        if (mod(i, 2) == 0) cycle pairs_pdo
        s = s + i
    end do pairs_pdo
    !$omp end parallel do
    if (s /= 25) error stop

    ! 3. !$omp do schedule(static) with named DO loop and cycle
    s = 0
    !$omp parallel default(none) private(i) reduction(+:s)
    !$omp do schedule(static)
    pairs_static: do i = 1, 10
        if (mod(i, 2) == 0) cycle pairs_static
        s = s + i
    end do pairs_static
    !$omp end do
    !$omp end parallel
    if (s /= 25) error stop

    ! 4. !$omp do schedule(static, 2) with named DO loop and cycle
    s = 0
    !$omp parallel default(none) private(i) reduction(+:s)
    !$omp do schedule(static, 2)
    pairs_static2: do i = 1, 10
        if (mod(i, 2) == 0) cycle pairs_static2
        s = s + i
    end do pairs_static2
    !$omp end do
    !$omp end parallel
    if (s /= 25) error stop

    ! 5. !$omp do schedule(dynamic, 2) with named DO loop and cycle
    s = 0
    !$omp parallel default(none) private(i) reduction(+:s)
    !$omp do schedule(dynamic, 2)
    pairs_dynamic2: do i = 1, 10
        if (mod(i, 2) == 0) cycle pairs_dynamic2
        s = s + i
    end do pairs_dynamic2
    !$omp end do
    !$omp end parallel
    if (s /= 25) error stop

    ! 6. Nested named DO loop inside !$omp parallel do
    s = 0
    !$omp parallel do default(none) private(i, j) reduction(+:s)
    outer_loop: do i = 1, 10
        if (mod(i, 2) == 0) cycle outer_loop
        inner_loop: do j = 1, 4
            if (mod(j, 2) == 0) cycle inner_loop
            s = s + i * j
        end do inner_loop
    end do outer_loop
    !$omp end parallel do
    if (s /= 100) error stop

    print *, "ok"
end program openmp_144
