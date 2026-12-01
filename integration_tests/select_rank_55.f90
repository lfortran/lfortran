module select_rank_55_mod
   ! SELECT RANK with an assumed-rank dummy that is associated with an
   ! assumed-size array: `rank (*)` is the block that runs, never `rank (n)`,
   ! and in it the selector is a rank 1 assumed-size array (F2018 11.1.10.3).
   implicit none
contains
   integer function which(b)
      integer, intent(in) :: b(..)
      which = -100
      select rank (b)
      rank (0)
         which = 0
      rank (1)
         which = 1
      rank (*)
         which = -1
      rank (2)
         which = 2
      rank default
         which = 99
      end select
   end function

   ! Without a `rank (*)` block an assumed-size array goes to `rank default`.
   integer function which_without_star(b)
      integer, intent(in) :: b(..)
      which_without_star = -100
      select rank (b)
      rank (1)
         which_without_star = 1
      rank (2)
         which_without_star = 2
      rank default
         which_without_star = 99
      end select
   end function

   ! Without `rank (*)` and `rank default` no block runs.
   integer function which_only_ranks(b)
      integer, intent(in) :: b(..)
      which_only_ranks = -100
      select rank (b)
      rank (1)
         which_only_ranks = 1
      rank (2)
         which_only_ranks = 2
      end select
   end function

   integer function sum_first(b, n) result(s)
      integer, intent(in) :: b(..)
      integer, intent(in) :: n
      integer :: i
      s = 0
      select rank (b)
      rank (*)
         if (rank(b) /= 1) error stop "rank (*): rank(b)"
         if (lbound(b, 1) /= 1) error stop "rank (*): lbound(b, 1)"
         do i = 1, n
            s = s + b(i)
         end do
         if (sum(b(1:n)) /= s) error stop "rank (*): sum(b(1:n))"
         if (sum_assumed_size(b(1:n), n) /= s) error stop "rank (*): b(1:n) to a(*)"
         if (sum_explicit_shape(b(1:n), n) /= s) error stop "rank (*): b(1:n) to a(n)"
      rank default
         s = -1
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

   subroutine fill(b, n)
      real, intent(inout) :: b(..)
      integer, intent(in) :: n
      integer :: i
      select rank (b)
      rank (0)
         b = -1.0
      rank (*)
         do i = 1, n
            b(i) = 10.0 * i
         end do
      rank default
         error stop "fill: rank default"
      end select
   end subroutine

   ! The associate name is the rank 1 assumed-size array.
   integer function sum_first_named(b, n) result(s)
      integer, intent(in) :: b(..)
      integer, intent(in) :: n
      integer :: i
      s = 0
      select rank (q => b)
      rank (2)
         s = -2
      rank (*)
         if (rank(q) /= 1) error stop "named rank (*): rank(q)"
         do i = 1, n
            s = s + q(i)
         end do
         if (sum_assumed_size(q(1:n), n) /= s) error stop "named rank (*): q(1:n) to a(*)"
      rank default
         s = -1
      end select
   end function

   subroutine rank_2(a)
      integer, intent(in) :: a(2, *)
      if (which(a) /= -1) error stop "which(a(2, *))"
      if (which_without_star(a) /= 99) error stop "which_without_star(a(2, *))"
      if (which_only_ranks(a) /= -100) error stop "which_only_ranks(a(2, *))"
      if (sum_first(a, 6) /= 21) error stop "sum_first(a(2, *))"
      if (sum_first_named(a, 5) /= 15) error stop "sum_first_named(a(2, *))"
   end subroutine

   subroutine rank_1(a)
      integer, intent(in) :: a(*)
      if (which(a) /= -1) error stop "which(a(*))"
      if (which_without_star(a) /= 99) error stop "which_without_star(a(*))"
      if (which_only_ranks(a) /= -100) error stop "which_only_ranks(a(*))"
      if (sum_first(a, 4) /= 10) error stop "sum_first(a(*))"
      if (sum_first_named(a, 3) /= 6) error stop "sum_first_named(a(*))"
   end subroutine

   subroutine rank_3_real(a)
      real, intent(inout) :: a(2, 2, *)
      call fill(a, 8)
   end subroutine
end module

program select_rank_55
   use select_rank_55_mod
   implicit none
   integer :: x(2, 3), y(6), z
   real :: r(2, 2, 2), r0
   x = reshape([1, 2, 3, 4, 5, 6], [2, 3])
   y = [1, 2, 3, 4, 5, 6]
   z = 7
   call rank_2(x)
   call rank_1(x)

   ! An array that is not assumed-size still selects its `rank (n)` block.
   if (which(z) /= 0) error stop "which(z)"
   if (which(y) /= 1) error stop "which(y)"
   if (which(x) /= 2) error stop "which(x)"
   if (which_without_star(x) /= 2) error stop "which_without_star(x)"
   if (which_only_ranks(y) /= 1) error stop "which_only_ranks(y)"
   if (sum_first(x, 6) /= -1) error stop "sum_first(x)"
   if (sum_first_named(x, 6) /= -2) error stop "sum_first_named(x)"
   if (sum_first_named(y, 6) /= -1) error stop "sum_first_named(y)"

   r = 0.0
   call rank_3_real(r)
   if (any(r /= reshape([10., 20., 30., 40., 50., 60., 70., 80.], [2, 2, 2]))) &
      error stop "fill(r)"
   r0 = 0.0
   call fill(r0, 1)
   if (r0 /= -1.0) error stop "fill(r0)"
   print *, "ok"
end program
