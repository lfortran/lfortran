program openmp_simd_01
    implicit none
    integer, parameter :: n = 100
    integer :: i, j, k, a(10), b(n), c(4, 5), s, t, bad
    real :: x(n), y(n), dot

    ! A SIMD loop
    !$omp simd
    do i = 1, 10
        a(i) = i
    end do
    print *, sum(a)
    if (sum(a) /= 55) error stop

    ! With an end directive
    !$omp simd
    do i = 1, n
        b(i) = 2*i
    end do
    !$omp end simd
    if (sum(b) /= n*(n + 1)) error stop

    ! A reduction, and clauses that only say how to vectorize
    do i = 1, n
        x(i) = i
        y(i) = 2
    end do
    dot = 0
    !$omp simd reduction(+:dot) safelen(8) simdlen(4)
    do i = 1, n
        dot = dot + x(i)*y(i)
    end do
    print *, dot
    if (abs(dot - n*(n + 1)) > 1e-3) error stop

    ! A private variable and a collapsed loop nest
    !$omp simd private(t) collapse(2)
    do j = 1, 5
        do i = 1, 4
            t = 10*i + j
            c(i, j) = t
        end do
    end do
    if (c(3, 4) /= 34 .or. sum(c) /= 560) error stop

    ! A SIMD loop in a parallel loop. Its private variable is shared by the
    ! threads of the parallel loop, and must not be written by the others.
    bad = 0
    s = 0
    !$omp parallel do private(i, k) reduction(+:bad, s)
    do j = 1, 2000
        !$omp simd private(t) reduction(+:s)
        do i = 1, 50
            t = i + j
            do k = 1, 20
                if (t /= i + j) bad = bad + 1
            end do
            s = s + t
        end do
    end do
    !$omp end parallel do
    print *, s, bad
    if (bad /= 0) error stop
    if (s /= 2000*50*51/2 + 50*2000*2001/2) error stop

    ! In a worksharing loop of a parallel region
    bad = 0
    !$omp parallel private(i, k) reduction(+:bad)
    !$omp do
    do j = 1, 2000
        !$omp simd private(t)
        do i = 1, 50
            t = i*j
            do k = 1, 20
                if (t /= i*j) bad = bad + 1
            end do
        end do
        !$omp end simd
    end do
    !$omp end do
    !$omp end parallel
    if (bad /= 0) error stop

    call sub(b, n)
    if (sum(b) /= 3*n) error stop
contains
    subroutine sub(v, m)
        integer, intent(in) :: m
        integer, intent(inout) :: v(m)
        integer :: l
        !$omp simd
        do l = 1, m
            v(l) = 3
        end do
    end subroutine
end program
