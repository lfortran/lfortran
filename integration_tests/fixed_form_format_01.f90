      program fixed_form_format_01
      implicit none
      character(len=80) :: buf

c     Adjacent single-quoted strings across continuation lines
      write(buf, 100) 1.0d0
  100 format(' hello '
     &       'world ', e14.7)
      if (trim(buf) /= ' hello world  0.1000000E+01') error stop 1

c     Adjacent single-quoted strings on the same line
      write(buf, 110) 42
  110 format('a' 'b' 'c ', i0)
      if (trim(buf) /= 'abc 42') error stop 2

c     Adjacent double-quoted strings on the same line and across lines
      write(buf, 120) 7
  120 format("foo " "bar "
     &       "baz=", i0)
      if (trim(buf) /= 'foo bar baz=7') error stop 3

c     Genuine escaped quotes inside single- and double-quoted strings
      write(buf, 130)
  130 format('don''t ', "say ""hi""")
      if (trim(buf) /= 'don''t say "hi"') error stop 4

c     Adjacent strings separated by a comment line before continuation
      write(buf, 140)
  140 format('part1-'
c     comment between adjacent string edit descriptors
     &       'part2')
      if (trim(buf) /= 'part1-part2') error stop 5

c     String genuinely continued across column 72 inside FORMAT
      write(buf, 150)
  150 format('1234567890123456789012345678901234567890123456789012345678
     &90')
      if (trim(buf) /= '123456789012345678901234567890123456789012345678
     &901234567890') error stop 6

      print *, "ok"
      end program fixed_form_format_01
