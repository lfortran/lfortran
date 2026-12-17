! A variable of a main program is saved implicitly, so an OpenMP THREADPRIVATE
! directive may name it without a SAVE statement: it gets Threadprivate
! storage.
program openmp_threadprivate_program_01
    implicit none
    integer :: cnt
    !$omp threadprivate(cnt)
    cnt = 1
    print *, cnt
end program openmp_threadprivate_program_01
