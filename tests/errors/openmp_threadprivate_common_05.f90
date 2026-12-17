! A character variable in a threadprivate common block is not supported yet
! by the LLVM backend.
subroutine openmp_threadprivate_common_05()
    implicit none
    character(len=4) :: c
    common /otc_blk/ c
    !$omp threadprivate(/otc_blk/)
    c = "ab"
end subroutine openmp_threadprivate_common_05
