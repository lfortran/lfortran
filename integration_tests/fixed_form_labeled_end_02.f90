      program fixed_form_labeled_end_02
C     The END statement of a main program can have a label, also if
C     external procedures follow
      implicit none
      integer :: total, i
      total = 0
      do i = 1, 4
         if (i == 3) goto 90
         call add_square(i, total)
      end do
      error stop 1
   90 if (total /= 5) error stop 2
      goto 99
      error stop 3
   99 end

      subroutine add_square(n, total)
      implicit none
      integer, intent(in) :: n
      integer, intent(inout) :: total
      total = total + n*n
   10 end

      integer function unused(n)
      implicit none
      integer, intent(in) :: n
      unused = n
   10 end function
