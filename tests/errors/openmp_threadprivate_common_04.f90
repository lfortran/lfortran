! An OpenMP THREADPRIVATE directive names a common block between slashes,
! as `/name/`: the name cannot be empty.
subroutine openmp_threadprivate_common_04()
    implicit none
    integer :: t
    common /otc_blk/ t
    !$omp threadprivate(//)
    t = 1
end subroutine openmp_threadprivate_common_04
