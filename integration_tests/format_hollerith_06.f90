      program format_hollerith_06
      implicit none
c     An nH edit descriptor that follows another item without a comma in a
c     fixed-form FORMAT statement: the blanks of its text are kept.
      character(len=60) :: s
      character(len=30) :: r(2)
      integer :: i
      real :: y
      i = 25
      y = 1.25
c     After another nH edit descriptor
      write (s, 10) i
      if (s /= 'no. of  rows: 25') error stop 1
c     After an nH edit descriptor that ends the line before
      write (s, 20) i
      if (s /= 'no. of  rows: 25') error stop 2
c     After an nH edit descriptor whose text looks like the next one
      write (s, 30) i
      if (s /= 'a 2h b (  c 25') error stop 3
c     After a character string
      write (s, 40) i
      if (s /= 'it''s  25') error stop 4
      write (s, 50) i
      if (s /= 'say " x  25') error stop 5
c     After a group
      write (s, 60) i, y
      if (s /= '25 y = 1.25') error stop 6
c     Three in a row, and after a slash
      write (r, 70) i
      if (r(1) /= 'a  b c') error stop 7
      if (r(2) /= 'd e  25') error stop 8
c     Digits that belong to the item before
      write (s, 80) y, i
      if (s /= '1.25   25h  i') error stop 9
      print *, 'ok'
   10 format(6Hno. of8H  rows: ,i2)
   20 format(6Hno. of
     1       8H  rows: ,i2)
   30 format(5Ha 2h 4Hb ( 3H c ,i2)
   40 format('it''s'2H  i2)
   50 format("say "" "3Hx  ,i2)
   60 format((i2)5H y = ,f4.2)
   70 format(2Ha 2H b2H c/2Hd 3He  i2)
   80 format(f4.2,i5,4Hh  i)
      end program format_hollerith_06
