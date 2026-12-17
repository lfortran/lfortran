module openmp_threadprivate_02_mod
    use omp_lib, only: omp_get_thread_num
    implicit none

contains

    ! An explicitly saved local.
    subroutine next_explicit(n)
        integer, intent(out) :: n
        integer, save :: count = 0
        !$omp threadprivate(count)
        count = count + 1
        n = count
    end subroutine next_explicit

    ! A local saved by its initialization.
    integer function next_implied()
        integer :: count = 10
        real :: sums(2) = [1.0, 2.0]
        !$omp threadprivate(count, sums)
        count = count + 1
        sums = sums + 1.0
        next_implied = count
        if (any(sums /= [real(count - 9), real(count - 8)])) next_implied = -1
    end function next_implied

    ! A saved local used in a parallel region of its own procedure keeps
    ! one value per thread across regions.
    subroutine region_in_own_procedure(first, nbad)
        logical, intent(in) :: first
        integer, intent(inout) :: nbad
        integer, save :: k
        !$omp threadprivate(k)
        integer :: tid
        !$omp parallel num_threads(4) private(tid) reduction(+:nbad)
        tid = omp_get_thread_num()
        if (.not. first) then
            if (k /= 100 + tid) nbad = nbad + 1
        end if
        k = 100 + tid
        !$omp barrier
        if (k /= 100 + tid) nbad = nbad + 1
        !$omp end parallel
        if (k /= 100) nbad = nbad + 1
    end subroutine region_in_own_procedure

end module openmp_threadprivate_02_mod

integer function next_external()
    integer, save :: count = 0
    !$omp threadprivate(count)
    count = count + 1
    next_external = count
end function next_external

program openmp_threadprivate_02
    use omp_lib, only: omp_get_thread_num, omp_set_dynamic
    use openmp_threadprivate_02_mod, only: next_explicit, next_implied, &
        region_in_own_procedure
    implicit none
    interface
        integer function next_external()
        end function next_external
    end interface
    integer, save :: calls = 0
    !$omp threadprivate(calls)
    integer :: k, n, nbad, tid

    call omp_set_dynamic(.false.)
    nbad = 0
    !$omp parallel num_threads(4) private(k, n, tid) reduction(+:nbad)
    tid = omp_get_thread_num()
    calls = 1000*tid
    do k = 1, 5
        call next_explicit(n)
        if (n /= k) nbad = nbad + 1
        if (next_implied() /= 10 + k) nbad = nbad + 1
        if (next_external() /= k) nbad = nbad + 1
        calls = calls + 1
    end do
    !$omp barrier
    if (calls /= 1000*tid + 5) nbad = nbad + 1
    !$omp end parallel
    print '(a,i0)', 'wrong values: ', nbad
    if (nbad /= 0) error stop

    ! Every thread keeps its copies for the next region.
    !$omp parallel num_threads(4) private(n, tid) reduction(+:nbad)
    tid = omp_get_thread_num()
    if (calls /= 1000*tid + 5) nbad = nbad + 1
    call next_explicit(n)
    if (n /= 6) nbad = nbad + 1
    if (next_implied() /= 16) nbad = nbad + 1
    !$omp end parallel
    print '(a,i0)', 'wrong values: ', nbad
    if (nbad /= 0) error stop

    call region_in_own_procedure(.true., nbad)
    call region_in_own_procedure(.false., nbad)
    print '(a,i0)', 'wrong values: ', nbad
    if (nbad /= 0) error stop
end program openmp_threadprivate_02
