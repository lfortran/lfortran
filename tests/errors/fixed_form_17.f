      subroutine clear(a)
      real a(..)
      select rank (a)
      rank (1)
         a = 0
      end
