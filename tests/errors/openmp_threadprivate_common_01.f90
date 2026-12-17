! An OpenMP THREADPRIVATE directive names a common block as `/name/`, not
! one of its variables.
subroutine openmp_threadprivate_common_01()
    implicit none
    integer :: t
    common /otc_blk/ t
    !$omp threadprivate(t)
    t = 1
end subroutine openmp_threadprivate_common_01
