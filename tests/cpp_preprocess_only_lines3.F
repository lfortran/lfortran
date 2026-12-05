C The -E output keeps the lines of the source in fixed form: the
C newlines of a macro invocation that spans lines stay in the expansion
C and are not added again after the output line
#define ADD(a, b) ((a) + (b))
      program cpp_preprocess_only_lines3
      implicit none
      integer :: i, j
#ifndef __GFORTRAN__
C GFortran's traditional-mode preprocessor joins the continuation lines
      i = ADD(1,
     &  2)
      j = ADD(i,
     &  ADD(3,
     &  4))
#else
      i = 3
      j = 10
#endif
      if (i /= 3) error stop
      if (j /= 10) error stop
      print *, i, j
      end program
