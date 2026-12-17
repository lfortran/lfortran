c     Fixed-form lines longer than 72 columns, -ffixed-line-length-132
      program fixed_form_line_length_01
      integer i, j, k
      character(len=200) s
      character(len=20) h
c     '+ 41' is in columns 73-76
      i = 1                                                             + 41
c     '+ 2' is in columns 120-122
      j = 1                                                                                                            + 2
c     '+ 1' starts in column 133, past the line length: ignored
      k = 5                                                                                                                         + 1
c     The continued literal is padded with blanks to column 132
      s = 'ab
     &cd'
c     The Hollerith text is in columns 68-77
      write (h, 100)
  100 format(                                                   10hABCDEFGHIJ)
      print *, i, j, k, index(s, 'cd')
      print *, h
      if (i /= 42) error stop
      if (j /= 3) error stop
      if (k /= 5) error stop
      if (s(1:2) /= 'ab') error stop
      if (index(s, 'cd') /= 122) error stop
      if (h /= 'ABCDEFGHIJ') error stop
      end program
