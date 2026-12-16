program openmp_atomic_privatize_01
    implicit none
    integer, parameter :: n = 1000
    real(8) :: total, a(n), b(n)
    integer :: i

    total = 0.0d0
    !$omp parallel do default(none) shared(total) private(i)
    do i = 1, n
        !$omp atomic
        total = total + real(i, 8)
    end do
    !$omp end parallel do
    if (abs(total - 500500.0d0) > 1.0d-9) error stop 1

    do i = 1, n
        a(i) = real(i, 8)
        b(i) = 2.0d0 * real(i, 8)
    end do
    !$omp parallel workshare default(none) shared(a, b)
    b = b + a
    !$omp end parallel workshare
    do i = 1, n
        if (abs(b(i) - 3.0d0 * real(i, 8)) > 1.0d-12) error stop 2
    end do
    print *, total, b(n)
end program openmp_atomic_privatize_01
