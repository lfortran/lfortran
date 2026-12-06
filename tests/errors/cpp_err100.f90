program cpp_err100
! #19778: a C preprocessor error in a file read by #include is reported at
! the line and file set by that file's own #line directive
#include "cpp_err100.h"
end program
