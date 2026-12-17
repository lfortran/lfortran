c     Fixed-form lines of any length, -ffixed-line-length-none
      program fixed_form_line_length_02
      integer i
      character(len=200) s
c     '+ 41' starts in column 150
      i = 1                                                                                                                                          + 41
c     The continued literal is not padded with blanks
      s = 'ab
     &cd'
      print *, i, index(s, 'cd')
      if (i /= 42) error stop
      if (s(1:4) /= 'abcd') error stop
      end program
