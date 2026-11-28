module select_rank_63_mod
   ! Inside the `rank (*)` block of `x`, the associate name `x` of a SELECT
   ! TYPE on another array is that other array. GFortran 15 rejects SELECT TYPE
   ! on a `class(*)` assumed-rank selector, so this test is not labeled
   ! `gfortran`.
   implicit none
contains
   integer function rank_of(y)
      class(*), intent(in) :: y(..)
      rank_of = rank(y)
   end function

   subroutine check(x, z)
      integer, intent(in) :: x(..)
      class(*), intent(in) :: z(..)
      select rank (x)
      rank (*)
         if (rank_of(x) /= 1) error stop "the selector x"
         select type (x => z)
         type is (integer)
            if (rank_of(x) /= 2) error stop "the associate name x"
         class default
            error stop "class default"
         end select
         if (x(2) /= 12) error stop "x(2) of the selector"
      rank default
         error stop "check: rank default"
      end select
   end subroutine

   subroutine forward(a)
      integer, intent(in) :: a(*)
      integer :: m(2, 3)
      m = 0
      call check(a, m)
   end subroutine
end module

program select_rank_63
   use select_rank_63_mod
   implicit none
   integer :: x(3)
   x = [11, 12, 13]
   call forward(x)
   print *, "ok"
end program
