module modules_sepcomp_omp_lib_01_m2
use modules_sepcomp_omp_lib_01_m1
implicit none

contains

integer function two()
two = 2*one()
end function

end module
