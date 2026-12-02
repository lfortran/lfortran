program cpp_include_err4
! #19634: a syntax error in a file read by #include is reported in that file
implicit none
integer :: i
#include "cpp_include_err4.h"
print *, i
end program
