program openmp_workshare_01
    implicit none
    integer, parameter :: n = 100
    real :: a(n), b(n), c(n), d(n), s, r, scale
    integer :: i

    ! 1. workshare inside parallel with implicit barrier before subsequent do
    a = 0.0
    b = 0.0
    s = 0.0
!$omp parallel shared(a, b, s) private(i) num_threads(4)
!$omp workshare
    a = 2.0
    s = sum(a**2)
!$omp end workshare
!$omp do
    do i = 1, n
        b(i) = a(i) + 1.0
    end do
!$omp end do
!$omp end parallel
    if (any(a /= 2.0)) error stop
    if (abs(s - 400.0) > 1.0e-5) error stop
    if (any(b /= 3.0)) error stop

    ! 2. parallel workshare with clauses (default(none), shared, firstprivate, num_threads)
    scale = 3.0
    c = 0.0
!$OMP PARALLEL WORKSHARE DEFAULT(NONE) SHARED(a, c) FIRSTPRIVATE(scale) NUM_THREADS(4)
    c = scale * a
    where (c > 5.0)
        c = c + 1.0
    end where
!$OMP END PARALLEL WORKSHARE
    if (any(c /= 7.0)) error stop

    ! 3. parallel workshare with reduction and compact endparallelworkshare
    r = 0.0
!$omp parallelworkshare default(none) shared(a) reduction(+:r) num_threads(4)
    r = r + sum(a)
!$omp endparallelworkshare
    if (abs(r - 200.0) > 1.0e-5) error stop

    ! 4. workshare with nowait
    d = 0.0
!$omp parallel shared(a, d) num_threads(4)
!$OMP WORKSHARE
    d = 4.0 * a
!$OMP END WORKSHARE NOWAIT
!$omp barrier
!$omp end parallel
    if (any(d /= 8.0)) error stop

    ! 5. orphaned workshare called from a parallel region and from serial code
    d = 0.0
!$omp parallel shared(a, d) num_threads(4)
    call orphaned_workshare(a, d, n)
!$omp end parallel
    if (any(d /= 10.0)) error stop

    a = 3.0
    d = 0.0
    call orphaned_workshare(a, d, n)
    if (any(d /= 15.0)) error stop

    print *, "ok"
contains

    subroutine orphaned_workshare(x, y, m)
        integer, intent(in) :: m
        real, intent(in) :: x(m)
        real, intent(out) :: y(m)
!$omp workshare
        y = 5.0 * x
!$omp endworkshare
    end subroutine orphaned_workshare

end program openmp_workshare_01
