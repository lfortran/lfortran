program cpp_include_warn1
! A #warning in a file read by #include is reported in that file
implicit none
integer :: x
#include "cpp_include_warn1.h"
x = 5
print *, x
end program
