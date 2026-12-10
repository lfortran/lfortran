program cpp_pre_185
    implicit none
    integer :: omp_ver
#if defined(_OPENMP)
#if _OPENMP <= 0
    error stop 1
#endif
    omp_ver = _OPENMP
    if (omp_ver <= 0) error stop 2
    print *, omp_ver
#else
    error stop 3
#endif
end program
