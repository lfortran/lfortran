#define VAL 42
#define SET_BAD(x) x = 99
program cpp_pre_183
    implicit none
    integer :: a
! Without --openmp, !$ and !$omp lines are ordinary Fortran comments and must
! not be scanned for quotes or break subsequent macro expansion.
!$  don't break the next line
!$omp  don't break the next line either
    a = VAL
!$  SET_BAD(a)
    if (a /= 42) error stop 1
end program cpp_pre_183
