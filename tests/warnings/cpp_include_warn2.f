      program cpp_include_warn2
c     Directives kept by --cpp in a file read by #include are
c     reported in that file
      implicit none
      integer :: x, y
#include "cpp_include_warn2.h"
#pragma main
      print *, x, y
      end program
