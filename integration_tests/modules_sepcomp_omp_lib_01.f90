program modules_sepcomp_omp_lib_01
! Nothing here calls an OpenMP procedure, so the program links without the
! OpenMP library. The module m2 uses omp_lib only through m1: its object file
! must not contain the procedures of omp_lib that call this library (#22387).
use modules_sepcomp_omp_lib_01_m2, only: two
implicit none

if (two() /= 2) error stop
print *, "ok"
end program
