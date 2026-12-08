program openmp_if_01
    use omp_lib
    implicit none

    integer, parameter :: n = 16
    integer :: i, a(n), total, nthreads, ndata, threshold, fp_val
    logical :: cond, in_par, run_par, was_par, outer_c, inner_c

    ! 1. parallel if(.false.) with num_threads(4): inactive parallel region, 1 thread
    cond = .false.
    in_par = .true.
    nthreads = -1
    !$omp parallel if(cond) num_threads(4) shared(in_par, nthreads)
    in_par = omp_in_parallel()
    nthreads = omp_get_num_threads()
    !$omp end parallel
    if (in_par) error stop 1
    if (nthreads /= 1) error stop 2

    ! 2. parallel if(.true.) with num_threads(4): active parallel region, 4 threads
    cond = .true.
    in_par = .false.
    nthreads = -1
    !$omp parallel if(cond) num_threads(4) shared(in_par, nthreads)
    !$omp single
    in_par = omp_in_parallel()
    nthreads = omp_get_num_threads()
    !$omp end single
    !$omp end parallel
    if (.not. in_par) error stop 3
    if (nthreads /= 4) error stop 4

    ! 3. parallel do with runtime logical expression, reduction, schedule
    threshold = 100
    ndata = 50
    a = 0
    total = 0
    !$omp parallel do if(ndata > threshold) num_threads(4) private(i) shared(a) &
    !$omp& reduction(+:total) schedule(static)
    do i = 1, n
        a(i) = i
        total = total + i
    end do
    !$omp end parallel do
    if (total /= n * (n + 1) / 2) error stop 5
    do i = 1, n
        if (a(i) /= i) error stop 6
    end do

    ndata = 200
    total = 0
    !$omp parallel do if(ndata > threshold) num_threads(4) private(i) shared(a) &
    !$omp& reduction(+:total) schedule(static)
    do i = 1, n
        a(i) = a(i) * 2
        total = total + a(i)
    end do
    !$omp end parallel do
    if (total /= n * (n + 1)) error stop 7
    do i = 1, n
        if (a(i) /= 2 * i) error stop 8
    end do

    ! 4. OpenMP 4.5+ directive-name-modifier: if(parallel: cond)
    cond = .false.
    in_par = .true.
    nthreads = -1
    !$omp parallel if(parallel: cond) num_threads(2) shared(in_par, nthreads)
    in_par = omp_in_parallel()
    nthreads = omp_get_num_threads()
    !$omp end parallel
    if (in_par) error stop 9
    if (nthreads /= 1) error stop 10

    cond = .true.
    in_par = .false.
    nthreads = -1
    !$omp parallel if(parallel: cond) num_threads(2) shared(in_par, nthreads)
    !$omp single
    in_par = omp_in_parallel()
    nthreads = omp_get_num_threads()
    !$omp end single
    !$omp end parallel
    if (.not. in_par) error stop 11
    if (nthreads /= 2) error stop 12

    ! 5. default(none): variable referenced only in if(run_par) need not be listed
    run_par = .false.
    was_par = .true.
    nthreads = -1
    !$omp parallel if(run_par) default(none) shared(was_par, nthreads) num_threads(2)
    was_par = omp_in_parallel()
    nthreads = omp_get_num_threads()
    !$omp end parallel
    if (was_par) error stop 13
    if (nthreads /= 1) error stop 14

    run_par = .true.
    was_par = .false.
    nthreads = -1
    !$omp parallel if(run_par) default(none) shared(was_par, nthreads) num_threads(2)
    !$omp single
    was_par = omp_in_parallel()
    nthreads = omp_get_num_threads()
    !$omp end single
    !$omp end parallel
    if (.not. was_par) error stop 15
    if (nthreads /= 2) error stop 16

    ! 6. firstprivate and compound logical expression with nested parentheses
    fp_val = 42
    cond = .false.
    !$omp parallel if(cond .and. (ndata > 0)) firstprivate(fp_val) shared(in_par)
    fp_val = fp_val + 10
    if (fp_val /= 52) error stop 17
    in_par = omp_in_parallel()
    !$omp end parallel
    if (fp_val /= 42) error stop 18
    if (in_par) error stop 19

    ! 7. Nested parallel regions with if(cond) referencing enclosing scope vars
    outer_c = .true.
    inner_c = .false.
    nthreads = -1
    !$omp parallel if(outer_c) num_threads(2) shared(inner_c, nthreads)
    !$omp single
    !$omp parallel if(inner_c) num_threads(2) shared(nthreads)
    nthreads = omp_get_num_threads()
    !$omp end parallel
    !$omp end single
    !$omp end parallel
    if (nthreads /= 1) error stop 20

    outer_c = .false.
    inner_c = .true.
    in_par = .false.
    nthreads = -1
    !$omp parallel if(outer_c) num_threads(2) shared(inner_c, in_par, nthreads)
    !$omp parallel if(inner_c) num_threads(2) shared(in_par, nthreads)
    !$omp single
    in_par = omp_in_parallel()
    nthreads = omp_get_num_threads()
    !$omp end single
    !$omp end parallel
    !$omp end parallel
    if (.not. in_par) error stop 21
    if (nthreads /= 2) error stop 22

    print *, "ok"
end program openmp_if_01
