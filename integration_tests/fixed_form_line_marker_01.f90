      program fixed_form_line_marker_01
      implicit none
      integer :: i, j
      character(len=80) :: s
c     A preprocessor line marker between a statement and its
c     continuation line is skipped like a comment line
      i = 1 +
# 7 "cont.F"
     & 2
      j = 10 *
# 10
     & 4
c     The literal ends at column 15; blanks fill columns 16 to 72
      s = '[abc
# 14 "cont.F"
     &def]'
      print *, i, j
      print *, s
      if (i /= 3) error stop
      if (j /= 40) error stop
      if (len_trim(s) /= 65) error stop
      if (s(1:61) /= '[abc') error stop
      if (s(62:) /= 'def]') error stop
      end program
