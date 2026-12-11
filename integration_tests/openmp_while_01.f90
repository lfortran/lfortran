program openmp_while_01
    implicit none
    integer :: i, s, nthreads, crit_sum, sel_sum

    ! 1. do while with cycle inside !$omp parallel
    nthreads = 0
    s = 0
!$omp parallel private(i) reduction(+:s, nthreads)
    nthreads = nthreads + 1
    i = 0
    do while (i < 5)
        i = i + 1
        if (i == 3) cycle
        s = s + i
    end do
!$omp end parallel
    if (nthreads < 1) error stop 1
    if (s /= 12 * nthreads) error stop 2

    ! 2. do while without cycle and with exit inside !$omp parallel
    nthreads = 0
    s = 0
!$omp parallel private(i) reduction(+:s, nthreads)
    nthreads = nthreads + 1
    i = 0
    do while (i < 10)
        i = i + 1
        if (i > 4) exit
        s = s + i
    end do
!$omp end parallel
    if (nthreads < 1) error stop 3
    if (s /= 10 * nthreads) error stop 4

    ! 3. do while containing nested !$omp critical inside !$omp parallel
    nthreads = 0
    crit_sum = 0
!$omp parallel private(i) shared(crit_sum) reduction(+:nthreads)
    nthreads = nthreads + 1
    i = 0
    do while (i < 4)
        i = i + 1
        if (i == 2) cycle
!$omp critical
        crit_sum = crit_sum + i
!$omp end critical
    end do
!$omp end parallel
    if (nthreads < 1) error stop 5
    if (crit_sum /= 8 * nthreads) error stop 6

    ! 4. select case inside !$omp parallel
    nthreads = 0
    sel_sum = 0
!$omp parallel private(i) reduction(+:sel_sum, nthreads)
    nthreads = nthreads + 1
    do i = 1, 4
        select case (i)
        case (1, 2)
            sel_sum = sel_sum + i
        case (3)
            sel_sum = sel_sum + 10
        case default
            sel_sum = sel_sum + 20
        end select
    end do
!$omp end parallel
    if (nthreads < 1) error stop 7
    if (sel_sum /= 33 * nthreads) error stop 8

    print *, "ok"
end program openmp_while_01
