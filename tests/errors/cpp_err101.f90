program cpp_err101
! #19778: C preprocessor diagnostics in files read by nested #include are
! reported at the lines and files set by each file's own #line directives,
! and each including file gets its own lines back after an #include
#line 50 "cpp_err101_main.F90"
#include "cpp_err101_outer.h"
#error in main after the include
end program
