module openmp_threadprivate_01_mod
    use omp_lib, only: omp_get_thread_num
    implicit none
    integer :: counter
    real :: values(3)
    !$omp threadprivate(counter, values)

contains

    ! The region refers to the threadprivate variables of its own module.
    subroutine set_in_module(nbad)
        integer, intent(inout) :: nbad
        integer :: tid
        !$omp parallel num_threads(4) private(tid) reduction(+:nbad)
        tid = omp_get_thread_num()
        counter = 10*tid + 1
        values = real(10*tid + 1)
        !$omp barrier
        if (.not. has_values(10*tid + 1)) nbad = nbad + 1
        !$omp end parallel
    end subroutine set_in_module

    logical function has_values(expected)
        integer, intent(in) :: expected
        has_values = counter == expected .and. all(values == real(expected))
    end function has_values

end module openmp_threadprivate_01_mod

program openmp_threadprivate_01
    use omp_lib, only: omp_get_thread_num, omp_set_dynamic
    use openmp_threadprivate_01_mod, only: counter, values, set_in_module, &
        has_values
    implicit none
    integer :: nbad, tid

    call omp_set_dynamic(.false.)
    nbad = 0
    !$omp parallel num_threads(4) private(tid) reduction(+:nbad)
    tid = omp_get_thread_num()
    counter = tid
    values = real(tid)
    !$omp barrier
    if (counter /= tid) nbad = nbad + 1
    if (any(values /= real(tid))) nbad = nbad + 1
    if (.not. has_values(tid)) nbad = nbad + 1
    !$omp end parallel
    print '(a,i0)', 'threads that lost their value: ', nbad
    if (nbad /= 0) error stop
    ! The initial thread keeps its own copy after the region.
    if (.not. has_values(0)) error stop

    call set_in_module(nbad)
    print '(a,i0)', 'threads that lost their value: ', nbad
    if (nbad /= 0) error stop
    if (.not. has_values(1)) error stop
end program openmp_threadprivate_01
