program cpp_include_err3
! #19640: an #error in a file read by #include does not move the
! location of an earlier diagnostic in a file with a \ continuation
#define A \
  1
#warning before include
#include "cpp_include_err3.h"
end program
