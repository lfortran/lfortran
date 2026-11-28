module select_rank_62_mod
   ! Inside the `rank (*)` block of `x`, an associate name `x` of another
   ! SELECT RANK is that other array, not the assumed-size selector.
   implicit none
contains
   integer function rank_of(y)
      integer, intent(in) :: y(..)
      rank_of = rank(y)
      if (rank(y) == 2) then
         if (any(shape(y) /= [2, 3])) error stop "shape(y)"
      end if
   end function

   subroutine check(x, z)
      integer, intent(in) :: x(..), z(..)
      select rank (x)
      rank (*)
         if (rank_of(x) /= 1) error stop "the selector x"
         if (x(2) /= 12) error stop "x(2) of the selector"
         select rank (x => z)
         rank (2)
            if (x(2, 3) /= 6) error stop "x(2, 3) of the associate name"
         rank default
            error stop "inner rank default"
         end select
         select rank (x => z)
         rank default
            if (rank_of(x) /= 2) error stop "the associate name x"
            if (rank_of(y=x) /= 2) error stop "the associate name x by keyword"
         end select
         if (rank_of(x) /= 1) error stop "the selector x again"
      rank default
         error stop "check: rank default"
      end select
   end subroutine

   subroutine forward(a)
      integer, intent(in) :: a(*)
      integer :: m(2, 3)
      m = reshape([1, 2, 3, 4, 5, 6], [2, 3])
      call check(a, m)
   end subroutine
end module

program select_rank_62
   use select_rank_62_mod
   implicit none
   integer :: x(3)
   x = [11, 12, 13]
   call forward(x)
   print *, "ok"
end program
