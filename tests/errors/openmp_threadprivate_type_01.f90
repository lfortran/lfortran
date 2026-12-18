! A threadprivate variable of a derived type that is not declared in a module
! is not supported yet.
program openmp_threadprivate_type_01
    implicit none
    type :: ott_point
        integer :: a
    end type ott_point
    type(ott_point), save :: p
    !$omp threadprivate(p)
    p%a = 1
    print *, p%a
end program openmp_threadprivate_type_01
