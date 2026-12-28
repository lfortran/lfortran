      program do_loop_shared_end_do_01
      implicit none
      integer :: i, j, k, m, total, passes
      integer :: grid(3,4)

! Two and three loops that end with the same `end do`
      do 10 j = 1, 4
      do 10 i = 1, 3
         grid(i,j) = 10*i + j
   10 end do
      if (sum(grid) /= 270) error stop
      total = 0
      do 20 i = 1, 2
      do 20 j = 1, 3
      do 20 k = 1, 4
         total = total + i*j*k
 20   enddo
      if (total /= 180) error stop

! `go to` the shared statement starts the next pass of the innermost loop
      total = 0
      passes = 0
      do 30 i = 1, 3
         passes = passes + 1
      do 30 j = 1, 5
         if (mod(j, 2) == 0) go to 30
         total = total + i*j
   30 end do
      if (total /= 54 .or. passes /= 3) error stop

! CYCLE and EXIT in the inner loop, and in the outer loop before it
      total = 0
      do 31 i = 1, 3
      do 31 j = 1, 5
         if (j == 2) cycle
         if (j == 4) exit
         total = total + i*j
   31 end do
      if (total /= 24) error stop
      total = 0
      passes = 0
      do 32 i = 1, 5
         passes = passes + 1
         if (i == 2) cycle
         if (i == 4) exit
      do 32 j = 1, 3
         total = total + i*j
   32 end do
      if (total /= 24 .or. passes /= 4) error stop

! The name after `end do` is the name of the innermost loop
      total = 0
      do 33 i = 1, 3
      inner: do 33 j = 1, 5
         do k = 1, 2
            if (j == 3) cycle inner
            if (j == 5) exit inner
            total = total + i*j
         end do
   33 end do inner
      if (total /= 84) error stop

! Inside of loops with another label, and with another loop before the end
      total = 0
      do 50 m = 1, 2
      do 40 i = 1, 2
         do k = 1, 3
            total = total + 1
         end do
      do 40 j = 1, 2
         total = total + 100
   40 end do
         total = total + 1000
   50 continue
      if (total /= 2812) error stop

! A statement on the same line follows all loops
      total = 0
      do 60 i = 1, 2
      do 60 j = 1, 2
         total = total + 1
   60 end do; total = 10*total
      if (total /= 40) error stop
      end program
