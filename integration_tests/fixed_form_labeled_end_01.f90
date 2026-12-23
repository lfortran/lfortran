      program fixed_form_labeled_end_01
      implicit none
      integer :: x, res
      res = 0
      x = 1
      select case (x)
      case (1)
          res = 10
          goto 20
          res = 99
      case default
          res = 20
20    end select
      if (res .ne. 10) error stop 1

      res = 0
      if (x .eq. 1) then
          res = 30
          goto 30
          res = 99
      else
          res = 40
30    end if
      if (res .ne. 30) error stop 2

      res = 0
      x = 2
      if (x .eq. 1) then
          res = 1
      else if (x .eq. 2) then
          res = 50
          goto 40
          res = 99
      else
          res = 3
40    endif
      if (res .ne. 50) error stop 3
      end program
