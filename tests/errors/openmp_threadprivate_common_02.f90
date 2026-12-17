! An OpenMP THREADPRIVATE directive names a common block that a COMMON
! statement of its scoping unit declares.
subroutine openmp_threadprivate_common_02()
    implicit none
    integer :: t
    common /otc_blk/ t
    !$omp threadprivate(/otc_other/)
    t = 1
end subroutine openmp_threadprivate_common_02
