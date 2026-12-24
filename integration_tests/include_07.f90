      program include_07
c     Fixed form: INCLUDE files without a newline at their end
      implicit none
      include 'nested.inc'
      integer total
      total = 0
      include 'add.inc'
      include 'continued.inc'
      include 'trailing.inc'
      include 'tab.inc'
      if (total == 18) then
        include 'trailing.inc'
      else
        error stop
      end if
      if (total /= 36) error stop
      print *, total
      end program
