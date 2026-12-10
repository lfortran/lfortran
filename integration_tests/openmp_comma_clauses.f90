program openmp_comma_clauses
    ! Optional commas separating OpenMP clauses
    implicit none
    integer :: i, j, s, a(10), b(10)

    ! Basic comma-separated clauses on parallel
    s = 42
!$omp parallel private(i), shared(s)
    i = s
    if (i /= 42) error stop
!$omp end parallel

    ! default(none), shared, private
    a = 0
!$omp parallel do default(none), shared(a), private(i)
    do i = 1, 10
        a(i) = i
    end do
!$omp end parallel do
    if (sum(a) /= 55) error stop

    ! default(shared), private, reduction
    s = 0
!$omp parallel do default(shared), private(i), reduction(+:s)
    do i = 1, 10
        s = s + a(i)
    end do
!$omp end parallel do
    if (s /= 55) error stop

    ! No whitespace around comma
    a = 0
!$omp parallel do private(i),shared(a)
    do i = 1, 10
        a(i) = 2 * i
    end do
!$omp end parallel do
    if (sum(a) /= 110) error stop

    ! Spaces before and after commas
    s = 0
!$omp parallel do private(i) , shared(a) , reduction(+:s)
    do i = 1, 10
        s = s + a(i)
    end do
!$omp end parallel do
    if (s /= 110) error stop

    ! Commas inside parentheses (schedule chunk size) and between clauses
    s = 0
!$omp parallel do schedule(static, 2), private(i), reduction(+:s)
    do i = 1, 10
        s = s + i
    end do
!$omp end parallel do
    if (s /= 55) error stop

    ! Commas inside parentheses (variable list) and between clauses, with num_threads
    b = 0
!$omp parallel do private(i, j), shared(b), num_threads(2)
    do i = 1, 10
        j = 3 * i
        b(i) = j
    end do
!$omp end parallel do
    if (sum(b) /= 165) error stop

    ! Free-form continuation with comma separator
    s = 0
!$omp parallel do default(shared), private(i), &
!$omp& reduction(+:s)
    do i = 1, 10
        s = s + b(i)
    end do
!$omp end parallel do
    if (s /= 165) error stop

    ! Mixed comma and blank separators
    s = 0
!$omp parallel do default(shared), private(i) reduction(+:s)
    do i = 1, 10
        s = s + i
    end do
!$omp end parallel do
    if (s /= 55) error stop

    ! Named critical with comma before hint clause
    s = 0
!$omp parallel do shared(s), private(i)
    do i = 1, 10
!$omp critical (lock_comma), hint(0)
        s = s + i
!$omp end critical (lock_comma)
    end do
!$omp end parallel do
    if (s /= 55) error stop

    print *, "OK"
end program
