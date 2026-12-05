program cpp_pre_150
! -D and -U options apply in command line order, and -U also removes
! predefined macros (see CMakeLists.txt)
implicit none
#ifdef A
error stop "-DA -UA leaves A undefined"
#endif
#ifndef B
error stop "-UB -DB=2 defines B"
#endif
#ifdef C
error stop "-DC=3 -U C leaves C undefined"
#endif
#ifdef F
error stop "-D'F(a)=a' -UF leaves F undefined"
#endif
#ifdef __LFORTRAN__
error stop "-U__LFORTRAN__ undefines __LFORTRAN__"
#endif
#ifdef __GFORTRAN__
error stop "-U__GFORTRAN__ undefines __GFORTRAN__"
#endif
if (B /= 2) error stop
if (D /= 4) error stop
print *, B, D
end program
