c With --cpp, a directive line produced by macro expansion between
c continuation lines, and directive lines in a file read by Fortran INCLUDE,
c are skipped by the fixed-form prescanner without suggesting `--cpp`.
#define D #define Y 1
      program cpp_err115
      integer x
      character(4) s
      x = 1 +
D
     & 2
      include 'cpp_err115.inc'
      print *, x, s
      end program
