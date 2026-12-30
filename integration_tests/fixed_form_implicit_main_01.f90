c     A main program without a PROGRAM statement whose END statement has
c     a label and is the last line of the file
      integer total, step
      total = 0
      do step = 1, 5
          total = total + step
          if (total .ge. 6) goto 90
      end do
      error stop 1
   90 if (total .eq. 6) goto 95
      error stop 2
   95 end
