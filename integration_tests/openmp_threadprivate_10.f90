! Every thread's copy of an OpenMP THREADPRIVATE array starts with the initial
! value of the declaration, also when the array is too large for its value to
! be folded.
module openmp_threadprivate_10_mod
    implicit none
    integer :: x(200000) = 5
    !$omp threadprivate(x)

contains

    subroutine check(nbad)
        integer, intent(inout) :: nbad
        real, save :: y(200, 1000) = 1.5
        !$omp threadprivate(y)
        if (any(x /= 5) .or. any(y /= 1.5)) nbad = nbad + 1
        !$omp barrier
        x = 6
        y = 2.5
    end subroutine check

end module openmp_threadprivate_10_mod

program openmp_threadprivate_10
    use omp_lib, only: omp_set_dynamic, omp_get_num_threads
    use openmp_threadprivate_10_mod, only: check
    implicit none
    integer :: nbad

    call omp_set_dynamic(.false.)
    nbad = 0
    !$omp parallel num_threads(4) reduction(+:nbad)
    if (omp_get_num_threads() /= 4) nbad = nbad + 1
    call check(nbad)
    !$omp end parallel
    print *, "nbad", nbad
    if (nbad /= 0) error stop
end program openmp_threadprivate_10
