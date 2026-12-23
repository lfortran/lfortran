      program goto14
c     A labeled END DO of a fixed-form DO WHILE loop is a branch target
      implicit none
      integer i, j, n
      n = 0
      i = 0
      do while (i .lt. 5)
         i = i + 1
         if (i .eq. 3) goto 100
         n = n + i
 100  enddo
      if (i .ne. 5) error stop 1
      if (n .ne. 12) error stop 2
c     Labels on the other statements of the loop
      n = 0
      i = 0
      do while (i .lt. 3)
         i = i + 1
         j = 0
 200     j = j + 1
         do while (j .lt. 3)
            if (j .eq. i) goto 300
            n = n + 1
 300        j = j + 1
         end do
 400  end do
      if (i .ne. 3) error stop 3
      if (n .ne. 4) error stop 4
      end
