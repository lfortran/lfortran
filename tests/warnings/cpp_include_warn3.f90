program cpp_include_warn3
! Free form with --cpp: directives kept by cpp between a continued
! character literal and its continuation are skipped with a warning
! reported in the file (main or #include'd) they come from
#define LEN 6
implicit none
character(LEN) :: s, t
#include "cpp_include_warn3.h"
t = 'xyz&
#pragma main
&uvw'
print *, s, t
end program
