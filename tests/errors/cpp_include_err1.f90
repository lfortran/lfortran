program cpp_include_err1
! An #error in a file read by #include is reported in that file
implicit none
integer :: i
#include "cpp_include_err1.h"
i = 1
end program
