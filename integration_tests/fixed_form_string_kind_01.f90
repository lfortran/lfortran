      program fixed_form_string_kind_01
C     Character literals with a kind prefix in fixed form
      implicit none
      integer, parameter :: ck = kind('x')
      character(len=12) :: word
      character(len=*), parameter :: fruit = ck_'fig'
      character(len=3) :: list(2) = [ck_'one', CK_"two"]

      if (len(fruit) /= 3 .or. fruit /= 'fig') error stop 1
      if (len(ck_'') /= 0 .or. len(1_"") /= 0) error stop 2
      if (list(1) /= 'one' .or. list(2) /= 'two') error stop 3

      word = 'plum'
      word = ck_'<'//trim(word)//CK _'>'
      if (word /= '<plum>') error stop 4
      if (word == ck_'<PLUM>') error stop 5

C     Delimiters and blanks inside of the value
      word = ck_'it''s "A b"'
      if (word /= "it's ""A b""") error stop 6
      word = 1_"say ""Hi"" '"
      if (word /= 'say "Hi" ''') error stop 7

C     As an argument, in a CASE and over two lines
      if (index('x_y', ck_'_') /= 2) error stop 8
      select case (trim(word(1:3)))
      case (ck_'say')
        word = ck_'half and
     & half'
      case default
        error stop 9
      end select
      if (word(1:8) /= 'half and') error stop 10
      print *, ck_'done'
      end program fixed_form_string_kind_01
