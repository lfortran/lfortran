program openmp_logical_if_01
    implicit none
    logical, parameter :: dbg_false = .false.
    logical, parameter :: dbg_true = .true.
    integer, parameter :: threshold_i = 5
    real, parameter :: threshold_r = 2.5
    logical :: verbose, flag
    integer :: i, hits, n
    real :: x

    ! 1. Direct LOGICAL host variable in IF inside !$omp parallel (.false. case)
    verbose = .false.
    hits = 0
!$omp parallel reduction(+:hits)
    if (verbose) then
        hits = hits + 1
    end if
!$omp end parallel
    if (hits /= 0) error stop

    ! 2. Direct LOGICAL host variable in IF inside !$omp parallel (.true. case)
    verbose = .true.
    hits = 0
!$omp parallel reduction(+:hits)
    if (verbose) then
        hits = hits + 1
    end if
!$omp end parallel
    if (hits < 1) error stop

    ! 3. Logical expressions (.not., .and., .or.) and else if with host LOGICAL variables
    flag = .false.
    verbose = .true.
    hits = 0
!$omp parallel reduction(+:hits)
    if (flag) then
        hits = hits + 100
    else if (verbose) then
        hits = hits + 1
    end if
    if (.not. flag) then
        hits = hits + 1
    end if
    if (flag .and. verbose) then
        hits = hits + 100
    end if
    if (flag .or. verbose) then
        hits = hits + 1
    end if
!$omp end parallel
    if (hits < 3 .or. mod(hits, 3) /= 0) error stop

    ! 4. LOGICAL, INTEGER, and REAL PARAMETER constants in IF inside !$omp parallel
    !    including default(none) shared(...)
    flag = .true.
    n = 10
    x = 3.0
    hits = 0
!$omp parallel default(none) shared(flag, n, x) private(i) reduction(+:hits)
    if (dbg_false) then
        hits = hits + 100
    end if
    if (dbg_true) then
        hits = hits + 1
    end if
    if (n > threshold_i .and. x > threshold_r) then
        hits = hits + 1
    end if
    do i = 1, 2
        if (dbg_false) then
            hits = hits + 100
        end if
        if (.not. flag .and. dbg_false) then
            hits = hits + 100
        end if
    end do
!$omp end parallel
    if (hits < 2 .or. mod(hits, 2) /= 0) error stop

    print *, "ok"
end program openmp_logical_if_01
