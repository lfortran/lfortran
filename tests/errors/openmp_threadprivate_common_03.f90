! An OpenMP THREADPRIVATE directive names a common block between slashes,
! as `/name/`: the closing slash is required.
subroutine openmp_threadprivate_common_03()
    implicit none
    integer :: t
    common /otc_blk/ t
    !$omp threadprivate(/otc_blk)
    t = 1
end subroutine openmp_threadprivate_common_03
