program cpp_err102
! #19778: a C preprocessor error in a file read by a nested #include is
! reported at the line and file set by that file's own #line directive
#include "cpp_err102_outer.h"
end program
