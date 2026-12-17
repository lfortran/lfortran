! An OpenMP THREADPRIVATE directive may name a variable of a procedure only
! if it has the save attribute.
subroutine openmp_threadprivate_save_01()
    implicit none
    integer :: counter
    !$omp threadprivate(counter)
    counter = 1
end subroutine openmp_threadprivate_save_01
