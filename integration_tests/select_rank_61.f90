module select_rank_61_mod
   ! A component of an element of a derived type selector in the `rank (*)`
   ! block of SELECT RANK, with and without an associate name.
   implicit none
   type :: select_rank_61_t
      integer :: i = 0
      real :: r(2) = 0.0
   end type
contains
   subroutine plain(b)
      type(select_rank_61_t), intent(inout) :: b(..)
      select rank (b)
      rank (*)
         b(2)%i = b(1)%i + 40
         b(3)%r(2) = 1.5
         if (b(2)%i /= 41) error stop "b(2)%i"
         if (b(3)%r(2) /= 1.5) error stop "b(3)%r(2)"
      rank (1)
         if (size(b) /= 3) error stop "plain: rank (1)"
      rank default
         error stop "plain: rank default"
      end select
   end subroutine

   subroutine named(b)
      type(select_rank_61_t), intent(inout) :: b(..)
      select rank (q => b)
      rank (*)
         q(3)%i = q(2)%i + q(1)%i
         if (any(q(1:3)%i /= [1, 41, 42])) error stop "q(1:3)%i"
      rank default
         error stop "named: rank default"
      end select
   end subroutine

   subroutine forward(a)
      type(select_rank_61_t), intent(inout) :: a(*)
      call plain(a)
      call named(a)
   end subroutine
end module

program select_rank_61
   use select_rank_61_mod
   implicit none
   type(select_rank_61_t) :: t(3), u(3)
   t%i = [1, 2, 3]
   call forward(t)
   if (any(t%i /= [1, 41, 42])) error stop "t%i"
   if (t(3)%r(2) /= 1.5) error stop "t(3)%r(2)"
   ! An array that is not assumed-size does not run the `rank (*)` block.
   call plain(u)
   if (any(u%i /= 0)) error stop "u%i"
   print *, "ok"
end program
