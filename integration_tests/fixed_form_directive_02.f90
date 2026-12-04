      program fixed_form_directive_02
c     Without --cpp, a line with `#` in column 1 between a line ending
c     inside a character literal or Hollerith text and its continuation
c     line is ignored with a warning, and the text continues
      implicit none
      character(10) :: s
      character(80) :: t
      character(59) :: h
      s = 'abc
#ifdef X
     &def'
      if (s /= 'abc       ') error stop
      t = "abc
#ifdef X
c     comment
#define Y 1

     &def"
      if (t(1:61) /= 'abc') error stop
      if (t(62:64) /= 'def') error stop
      write(h, 10)
   10 format(59habcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123
#endif
     &X Z)
      if (h(1:4) /= 'abcd') error stop
      if (h(53:56) /= '0123') error stop
      if (h(57:59) /= 'X Z') error stop
      print *, s
      print *, trim(t)
      print *, h
      end program
