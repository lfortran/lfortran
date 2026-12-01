module select_rank_56_mod
   ! The selector of a `rank (*)` block passed on as a whole array. GFortran 15
   ! passes its descriptor instead of the data, so this test is not labeled
   ! `gfortran`.
   implicit none
contains
   integer function which(b)
      integer, intent(in) :: b(..)
      select rank (b)
      rank (1)
         which = 1
      rank (2)
         which = 2
      rank (*)
         which = -1
      rank default
         which = 99
      end select
   end function

   integer function sum_assumed_size(a, n) result(s)
      integer, intent(in) :: a(*)
      integer, intent(in) :: n
      s = sum(a(1:n))
   end function

   integer function sum_explicit_shape(a, n) result(s)
      integer, intent(in) :: n
      integer, intent(in) :: a(n)
      s = sum(a)
   end function

   subroutine double_all(a, n)
      integer, intent(in) :: n
      integer, intent(inout) :: a(*)
      a(1:n) = 2 * a(1:n)
   end subroutine

   subroutine check(b, n, total)
      integer, intent(inout) :: b(..)
      integer, intent(in) :: n, total
      select rank (b)
      rank (*)
         if (sum_assumed_size(b, n) /= total) error stop "b to a(*)"
         if (sum_explicit_shape(b, n) /= total) error stop "b to a(n)"
         if (which(b) /= -1) error stop "b to an assumed-rank dummy"
         call double_all(b, n)
         if (sum_assumed_size(b, n) /= 2 * total) error stop "b to an intent(inout) a(*)"
      rank default
         error stop "check: rank default"
      end select
   end subroutine

   subroutine check_named(b, n, total)
      integer, intent(inout) :: b(..)
      integer, intent(in) :: n, total
      select rank (q => b)
      rank (*)
         if (sum_assumed_size(q, n) /= total) error stop "q to a(*)"
         if (sum_explicit_shape(q, n) /= total) error stop "q to a(n)"
         if (which(q) /= -1) error stop "q to an assumed-rank dummy"
      rank default
         error stop "check_named: rank default"
      end select
   end subroutine

   subroutine rank_2(a)
      integer, intent(inout) :: a(2, *)
      call check(a, 6, 21)
      call check_named(a, 6, 42)
   end subroutine

   subroutine rank_1(a)
      integer, intent(inout) :: a(*)
      call check(a, 4, 20)
      call check_named(a, 4, 40)
   end subroutine
end module

program select_rank_56
   use select_rank_56_mod
   implicit none
   integer :: x(2, 3)
   x = reshape([1, 2, 3, 4, 5, 6], [2, 3])
   call rank_2(x)
   if (any(x /= reshape([2, 4, 6, 8, 10, 12], [2, 3]))) error stop "x after rank_2"
   call rank_1(x)
   if (any(x /= reshape([4, 8, 12, 16, 10, 12], [2, 3]))) error stop "x after rank_1"
   print *, "ok"
end program
