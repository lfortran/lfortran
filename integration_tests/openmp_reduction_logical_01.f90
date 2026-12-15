program openmp_reduction_logical_01
    implicit none
    integer :: i, n, threads
    logical :: any_found, none_found, keep_true
    logical :: all_pos, not_all_pos, keep_false
    logical :: eqv_even, eqv_odd, neqv_even, neqv_odd
    logical :: arr_or(4), arr_and(4)
    logical(1) :: l1_or, l1_and

    n = 100
    threads = 4

    ! .or. reduction: becomes true
    any_found = .false.
    !$omp parallel do default(none) schedule(dynamic,1) num_threads(threads) shared(n) reduction(.or.:any_found)
    do i = 1, n
        if (i == 42) any_found = .true.
    end do
    !$omp end parallel do
    if (.not. any_found) error stop 1

    ! .or. reduction: stays false
    none_found = .false.
    !$omp parallel do num_threads(4) reduction(.OR.:none_found)
    do i = 1, n
        if (i > n) none_found = .true.
    end do
    !$omp end parallel do
    if (none_found) error stop 2

    ! .or. reduction: preserves initial .true.
    keep_true = .true.
    !$omp parallel do num_threads(4) reduction(.or.:keep_true)
    do i = 1, n
        if (i > n) keep_true = .true.
    end do
    !$omp end parallel do
    if (.not. keep_true) error stop 3

    ! .and. reduction: stays true
    all_pos = .true.
    !$omp parallel do num_threads(4) reduction(.and.:all_pos)
    do i = 1, n
        all_pos = all_pos .and. (i > 0)
    end do
    !$omp end parallel do
    if (.not. all_pos) error stop 4

    ! .and. reduction: becomes false
    not_all_pos = .true.
    !$omp parallel do num_threads(4) reduction(.AND.:not_all_pos)
    do i = 1, n
        not_all_pos = not_all_pos .and. (i /= 50)
    end do
    !$omp end parallel do
    if (not_all_pos) error stop 5

    ! .and. reduction: preserves initial .false.
    keep_false = .false.
    !$omp parallel do num_threads(4) reduction(.and.:keep_false)
    do i = 1, n
        keep_false = keep_false .and. (i > 0)
    end do
    !$omp end parallel do
    if (keep_false) error stop 6

    ! .eqv. reduction: 2 false iterations (even) -> stays .true.
    eqv_even = .true.
    !$omp parallel do num_threads(4) reduction(.eqv.:eqv_even)
    do i = 1, n
        eqv_even = eqv_even .eqv. (i /= 10 .and. i /= 20)
    end do
    !$omp end parallel do
    if (.not. eqv_even) error stop 7

    ! .eqv. reduction: 3 false iterations (odd) -> becomes .false.
    eqv_odd = .true.
    !$omp parallel do num_threads(4) reduction(.EQV.:eqv_odd)
    do i = 1, n
        eqv_odd = eqv_odd .eqv. (i /= 10 .and. i /= 20 .and. i /= 30)
    end do
    !$omp end parallel do
    if (eqv_odd) error stop 8

    ! .neqv. reduction: 2 true iterations (even) -> stays .false.
    neqv_even = .false.
    !$omp parallel do num_threads(4) reduction(.neqv.:neqv_even)
    do i = 1, n
        neqv_even = neqv_even .neqv. (i == 10 .or. i == 20)
    end do
    !$omp end parallel do
    if (neqv_even) error stop 9

    ! .neqv. reduction: 3 true iterations (odd) -> becomes .true.
    neqv_odd = .false.
    !$omp parallel do num_threads(4) reduction(.NEQV.:neqv_odd)
    do i = 1, n
        neqv_odd = neqv_odd .neqv. (i == 10 .or. i == 20 .or. i == 30)
    end do
    !$omp end parallel do
    if (.not. neqv_odd) error stop 10

    ! Array logical reductions
    arr_or = [.false., .false., .true., .false.]
    !$omp parallel do num_threads(4) reduction(.or.:arr_or)
    do i = 1, n
        if (i == 1) arr_or(1) = .true.
        if (i == 50) arr_or(4) = .true.
    end do
    !$omp end parallel do
    if (.not. arr_or(1) .or. arr_or(2) .or. .not. arr_or(3) .or. .not. arr_or(4)) error stop 11

    arr_and = [.true., .true., .false., .true.]
    !$omp parallel do num_threads(4) reduction(.and.:arr_and)
    do i = 1, n
        if (i == 25) arr_and(2) = .false.
    end do
    !$omp end parallel do
    if (.not. arr_and(1) .or. arr_and(2) .or. arr_and(3) .or. .not. arr_and(4)) error stop 12

    ! Non-default logical kind
    l1_or = .false._1
    l1_and = .true._1
    !$omp parallel do num_threads(4) reduction(.or.:l1_or) reduction(.and.:l1_and)
    do i = 1, n
        if (i == 7) l1_or = .true._1
        if (i == 77) l1_and = .false._1
    end do
    !$omp end parallel do
    if (.not. l1_or) error stop 13
    if (l1_and) error stop 14

    print *, "PASS"
end program
