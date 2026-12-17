program openmp_proc_bind_clause_01
    ! proc_bind clause on parallel and combined parallel constructs
    implicit none
    integer :: a(100), b(100), i, s, n1, n2

    a = 0
    !$omp parallel do proc_bind(close)
    do i = 1, 100
        a(i) = i
    end do
    !$omp end parallel do
    if (sum(a) /= 5050) error stop 1

    !$omp parallel do proc_bind(spread) shared(a)
    do i = 1, 100
        a(i) = a(i) + i
    end do
    !$omp end parallel do
    if (sum(a) /= 10100) error stop 2

    s = 0
    !$omp parallel do proc_bind(master) reduction(+:s)
    do i = 1, 100
        s = s + a(i)
    end do
    !$omp end parallel do
    if (s /= 10100) error stop 3

    s = 0
    !$omp parallel do PROC_BIND(Primary) num_threads(2) reduction(+:s)
    do i = 1, 100
        s = s + i
    end do
    !$omp end parallel do
    if (s /= 5050) error stop 4

    s = 0
    !$omp parallel proc_bind(close) reduction(+:s)
    !$omp do
    do i = 1, 100
        s = s + i
    end do
    !$omp end do
    !$omp end parallel
    if (s /= 5050) error stop 5

    !$omp parallel proc_bind(spread) shared(a)
    !$omp do
    do i = 1, 100
        a(i) = a(i) - i
    end do
    !$omp end do
    !$omp end parallel
    if (sum(a) /= 5050) error stop 6

    s = 0
    !$omp parallel proc_bind(master) reduction(+:s)
    !$omp do
    do i = 1, 100
        s = s + a(i)
    end do
    !$omp end do
    !$omp end parallel
    if (s /= 5050) error stop 7

    s = 0
    !$omp parallel proc_bind(primary) reduction(+:s)
    !$omp do
    do i = 1, 100
        s = s + 2*i
    end do
    !$omp end do
    !$omp end parallel
    if (s /= 10100) error stop 8

    n1 = 0
    n2 = 0
    !$omp parallel sections proc_bind(close)
    !$omp section
    n1 = 1
    !$omp section
    n2 = 2
    !$omp end parallel sections
    if (n1 /= 1 .or. n2 /= 2) error stop 9

    !$omp parallel do simd proc_bind(spread)
    do i = 1, 100
        a(i) = 3*i
    end do
    !$omp end parallel do simd
    if (sum(a) /= 15150) error stop 10

    b = 0
    !$omp parallel workshare proc_bind(close)
    b = a + 1
    !$omp end parallel workshare
    if (sum(b) /= 15250) error stop 11

    !$omp teams num_teams(1)
    !$omp distribute parallel do proc_bind(primary)
    do i = 1, 100
        b(i) = i
    end do
    !$omp end distribute parallel do
    !$omp end teams
    if (sum(b) /= 5050) error stop 12

    s = 0
    !$omp parallel if(.false.) proc_bind(spread) reduction(+:s)
    s = s + 1
    !$omp end parallel
    if (s /= 1) error stop 13

    print *, "ok"
end program openmp_proc_bind_clause_01
