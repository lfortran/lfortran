! With --cpp, directive lines in a file read by Fortran INCLUDE are not
! preprocessed. The warnings, including the one for the directive line
! between continuation lines, must not suggest `--cpp`.
program cpp_err114
integer :: x
include "cpp_err114.inc"
print *, x
end program
