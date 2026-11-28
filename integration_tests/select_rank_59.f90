module select_rank_59_mod
   ! The selector of a `rank (*)` block passed by keyword. The dummy sees the
   ! same rank 1 assumed-size array as by position. GFortran 15 passes the
   ! descriptor of the selector, so this test is not labeled `gfortran`.
   implicit none
   type :: select_rank_59_t
   contains
      procedure :: rank_of_bound
      procedure, nopass :: rank_of_nopass => rank_of
   end type
contains
   ! The rank of `b`, negative if it is assumed-size.
   integer function rank_of(b)
      integer, intent(in) :: b(..)
      select rank (b)
      rank (*)
         rank_of = -rank(b)
      rank default
         rank_of = rank(b)
      end select
   end function

   integer function rank_of_bound(self, b)
      class(select_rank_59_t), intent(in) :: self
      integer, intent(in) :: b(..)
      rank_of_bound = rank_of(b)
   end function

   subroutine get_rank(r, b)
      integer, intent(out) :: r
      integer, intent(in), optional :: b(..)
      r = 0
      if (present(b)) r = rank_of(b)
   end subroutine

   integer function sum_assumed_size(n, a) result(s)
      integer, intent(in) :: n
      integer, intent(in) :: a(*)
      s = sum(a(1:n))
   end function

   subroutine check(b, n, total)
      integer, intent(in) :: b(..)
      integer, intent(in) :: n, total
      type(select_rank_59_t) :: t
      integer :: r
      select rank (b)
      rank (*)
         if (rank_of(b) /= -1) error stop "by position"
         if (rank_of(b=b) /= -1) error stop "by keyword"
         if (t%rank_of_bound(b=b) /= -1) error stop "type-bound, by keyword"
         if (t%rank_of_nopass(b=b) /= -1) error stop "nopass, by keyword"
         call get_rank(r, b=b)
         if (r /= -1) error stop "subroutine, by keyword"
         call get_rank(b=b, r=r)
         if (r /= -1) error stop "subroutine, all by keyword"
         if (sum_assumed_size(n, a=b) /= total) error stop "a(*), by keyword"
      rank default
         error stop "check: rank default"
      end select
   end subroutine

   subroutine check_named(b)
      integer, intent(in) :: b(..)
      select rank (q => b)
      rank (*)
         if (rank_of(b=q) /= -1) error stop "associate name, by keyword"
      rank default
         error stop "check_named: rank default"
      end select
   end subroutine

   subroutine rank_2(a)
      integer, intent(in) :: a(2, *)
      call check(a, 6, 21)
      call check_named(a)
   end subroutine

   subroutine rank_1(a)
      integer, intent(in) :: a(*)
      call check(a, 4, 10)
      call check_named(a)
   end subroutine
end module

program select_rank_59
   use select_rank_59_mod
   implicit none
   integer :: x(2, 3)
   x = reshape([1, 2, 3, 4, 5, 6], [2, 3])
   call rank_2(x)
   call rank_1(x)
   if (rank_of(b=x) /= 2) error stop "x(2, 3) by keyword"
   print *, "ok"
end program
