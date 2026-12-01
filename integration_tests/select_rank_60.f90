module select_rank_60_mod
   ! SELECT TYPE with an associate name inside the `rank (*)` block of SELECT
   ! RANK: the associate name is the rank 1 assumed-size array too. GFortran 15
   ! rejects SELECT RANK on a `class(*)` selector, so this test is not labeled
   ! `gfortran`.
   implicit none
contains
   integer function first_two(b) result(s)
      class(*), intent(in) :: b(..)
      s = 0
      select rank (b)
      rank (*)
         select type (z => b)
         type is (integer)
            s = z(1) + sum(z(1:2))
         type is (real)
            s = nint(z(2)) + 100
         class default
            s = -1
         end select
      rank (1)
         select type (z => b)
         type is (integer)
            s = 1000 + sum(z(1:2))
         end select
      end select
   end function

   subroutine double_second(b)
      class(*), intent(inout) :: b(..)
      select rank (q => b)
      rank (*)
         select type (z => q)
         type is (integer)
            z(2) = 2 * z(2)
         end select
      end select
   end subroutine

   subroutine integers(a)
      integer, intent(inout) :: a(2, *)
      if (first_two(a) /= 4) error stop "integer a(2, *)"
      call double_second(a)
   end subroutine

   subroutine reals(a)
      real, intent(in) :: a(*)
      if (first_two(a) /= 103) error stop "real a(*)"
   end subroutine
end module

program select_rank_60
   use select_rank_60_mod
   implicit none
   integer :: x(2, 2), y(3)
   real :: r(3)
   x = reshape([1, 2, 3, 4], [2, 2])
   y = [1, 2, 3]
   r = [1.5, 2.6, 3.5]
   call integers(x)
   if (any(x /= reshape([1, 4, 3, 4], [2, 2]))) error stop "x after double_second"
   call reals(r)
   ! An array that is not assumed-size takes the `rank (1)` block.
   if (first_two(y) /= 1003) error stop "integer y(3)"
   print *, "ok"
end program
