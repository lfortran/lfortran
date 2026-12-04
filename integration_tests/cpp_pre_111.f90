program cpp_pre_111
! LFortran predefines __LFORTRAN (value 1, like __LFORTRAN__) in --cpp mode,
! as used by compiler-detection headers (issue #19168).
implicit none
integer :: n
n = 0
#ifdef __GFORTRAN__
n = 4
#else
#if defined(__LFORTRAN)
n = n + 1
#else
error stop "__LFORTRAN is not defined"
#endif
#if __LFORTRAN
n = n + 1
#else
error stop "#if __LFORTRAN is false"
#endif
#if __LFORTRAN == __LFORTRAN__
n = n + 1
#else
error stop "__LFORTRAN /= __LFORTRAN__"
#endif
#if defined(__LFORTRAN) || defined(__LFORT__)
n = n + 1
#elif defined(__LFORTRAN__)
error stop "recognized __LFORTRAN__ only"
#else
error stop "unknown compiler"
#endif
#endif
print *, n
if (n /= 4) error stop
end program
