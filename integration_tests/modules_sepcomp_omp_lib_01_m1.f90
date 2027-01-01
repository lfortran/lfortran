module modules_sepcomp_omp_lib_01_m1
use omp_lib
implicit none

! The generic procedure must not keep omp_get_nested in the object file of m2
interface nested
    procedure omp_get_nested
end interface

contains

integer function one()
one = 1
end function

end module
