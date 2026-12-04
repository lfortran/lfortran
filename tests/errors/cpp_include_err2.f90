program cpp_include_err2
! An #error two #include levels deep is reported in the innermost file, also
! after backslash-continued directives in every file
implicit none
#define FOO \
  1
integer :: i
#include "cpp_include_err2_outer.h"
i = FOO
end program
