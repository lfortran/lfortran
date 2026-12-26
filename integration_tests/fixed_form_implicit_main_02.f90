c     A main program without a PROGRAM statement, followed by procedures;
c     the last line of the file is not a plain END
      integer count, triple
      external raise, triple
      count = 4
      call raise(count)
      if (count .ne. 5) error stop 1
      if (triple(count) .ne. 15) error stop 2
      if (count .lt. 0) goto 70
      print *, count
   70 end

      integer function triple(n)
      integer n
      triple = 3*n
      end function

      subroutine raise(n)
      integer n
      n = n + 1
      end subroutine raise
