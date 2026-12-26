      program fixed_form_associate_01
c     ASSOCIATE constructs in fixed form
      implicit none
      type box
        integer :: w
        real :: h(3)
      end type box
      type(box) :: crates(2)
      integer :: i, total, associate(2)

      crates(1) = box(3, [1.0, 2.0, 3.0])
      crates(2) = box(5, [4.0, 5.0, 6.0])

      associate (c => crates(2))
        c%w = c%w + 1
        c%h(2) = -c%h(2)
      end associate
      if (crates(2)%w /= 6) error stop 1
      if (crates(2)%h(2) /= -5.0) error stop 2

C     Several names, a continuation line, blanks inside of the keywords
      as sociate (left => crates(1)%w, right => crates(2)%w,
     &            twice => 2*crates(1)%w)
         if (left + right /= 9) error stop 3
         if (twice /= 6) error stop 4
      endassociate

C     Constructs inside, and an ASSOCIATE inside of other constructs
      total = 0
      do i = 1, 2
        associate (h => crates(i)%h)
          if (i == 1) then
            associate (last => h(3))
              total = total + nint(last)
            end associate
          else
            total = total + 10*nint(h(1))
          end if
        end associate
      end do
      if (total /= 43) error stop 5

      associate (a => crates(1)%h); a = a + 1; end associate
      if (any(crates(1)%h /= [2.0, 3.0, 4.0])) error stop 6

C     An array of this name is not the construct
      associate(1) = 7
      associate(2) = associate(1) + 1
      if (sum(associate) /= 15) error stop 7
      print *, total
      end program fixed_form_associate_01
