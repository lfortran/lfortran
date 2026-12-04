program cpp_include_err5
! #19634: a semantic error in a file read by a nested #include is reported
! in that file, after \ continuation lines in the including files
implicit none
#define N \
  3
integer :: i(N)
#include "cpp_include_err5_outer.h"
print *, i
end program
