program openmp_simd_02
    implicit none
    integer, parameter :: n = 100
    integer :: i, j, s, t, c(4, 5), d(10)
    real :: a(n), b(n)

    ! parallel do simd with reduction and explicit end directive
    s = 0
    !$omp parallel do simd reduction(+:s)
    do i = 1, 10
        s = s + i
    end do
    !$omp end parallel do simd
    if (s /= 55) error stop

    ! parallel do simd without end directive (optional end directive)
    d = 0
    !$omp parallel do simd
    do i = 1, 10
        d(i) = i
    end do
    d(1) = -1
    if (d(1) /= -1 .or. sum(d) /= 53) error stop

    ! parallel do simd with default(none), shared, private, schedule
    a = 2.0
    b = 0.0
    !$omp parallel do simd default(none) shared(a, b) private(i) schedule(static)
    do i = 1, n
        b(i) = 3.0 * a(i)
    end do
    !$omp end parallel do simd
    if (any(b /= 6.0)) error stop

    ! parallel do simd with private, simdlen, and collapse
    !$omp parallel do simd private(t) collapse(2) simdlen(4)
    do j = 1, 5
        do i = 1, 4
            t = 10 * i + j
            c(i, j) = t
        end do
    end do
    !$omp end parallel do simd
    if (c(3, 4) /= 34 .or. sum(c) /= 560) error stop

    ! do simd inside parallel with explicit end do simd
    s = 0
    !$omp parallel shared(a) private(t) reduction(+:s)
    !$omp do simd schedule(static)
    do i = 1, n
        t = i
        a(i) = real(t)
        s = s + t
    end do
    !$omp end do simd
    !$omp end parallel
    if (s /= n * (n + 1) / 2) error stop
    if (abs(sum(a) - real(n * (n + 1) / 2)) > 1e-3) error stop

    ! do simd inside parallel without end do simd, with simdlen
    b = 0.0
    !$omp parallel shared(b)
    !$omp do simd simdlen(4)
    do i = 1, n
        b(i) = real(2 * i)
    end do
    !$omp end parallel
    if (abs(sum(b) - real(n * (n + 1))) > 1e-3) error stop

    ! blank-omitted combined directive spellings
    s = 0
    !$omp paralleldosimd reduction(+:s)
    do i = 1, 20
        s = s + i
    end do
    !$omp endparalleldosimd
    if (s /= 210) error stop

    d = 0
    !$omp parallel shared(d)
    !$omp dosimd
    do i = 1, 10
        d(i) = 3 * i
    end do
    !$omp enddosimd
    !$omp end parallel
    if (sum(d) /= 165) error stop

    print *, s, sum(d)
end program openmp_simd_02
