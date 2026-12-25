c     The main program starts with the declaration of an array whose
c     name starts with "function"
      integer functionx(3)
      functionx = 7
      if (sum(functionx) /= 21) error stop 1
      if (functiony(functionx(1)) /= 8) error stop 2
      print *, functionx, functiony(1)
      contains
      integer function functiony(n)
      integer, intent(in) :: n
      functiony = n + 1
      end function functiony
      end
