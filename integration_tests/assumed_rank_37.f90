module assumed_rank_37_mod
   ! Callees with assumed-rank dummies, two of them bind(c).
   use, intrinsic :: iso_c_binding, only: c_int
   implicit none
contains
   ! -1 for RANK (*) after checking that the elements are 1, 2, ..., n;
   ! otherwise the rank selected by SELECT RANK.
   integer function which(x, n) result(k)
      integer, intent(in) :: x(..)
      integer, intent(in) :: n
      integer :: i
      k = -100
      select rank (x)
      rank (*)
         do i = 1, n
            if (x(i) /= i) error stop "RANK (*): element"
         end do
         k = -1
      rank (1)
         k = 1
      rank (2)
         k = 2
      rank default
         k = 0
      end select
   end function

   subroutine which_c(x, n, k) bind(c)
      integer(c_int), intent(in) :: x(..)
      integer(c_int), intent(in), value :: n
      integer(c_int), intent(out) :: k
      integer :: i
      k = -100
      select rank (x)
      rank (*)
         do i = 1, n
            if (x(i) /= i) error stop "bind(c) RANK (*): element"
         end do
         k = -1
      rank (1)
         k = 1
      rank default
         k = 0
      end select
   end subroutine

   subroutine rank_of(x, r) bind(c)
      type(*), intent(in) :: x(..)
      integer(c_int), intent(out) :: r
      r = rank(x)
   end subroutine
end module

program assumed_rank_37
   ! Regression for #17319: an assumed-size actual argument associated with
   ! an assumed-rank dummy (F2023 15.5.2.5) has the actual's rank and is
   ! selected by RANK (*).
   use assumed_rank_37_mod
   implicit none
   integer(c_int) :: a(3) = [1, 2, 3]
   integer(c_int) :: b(2, 3) = reshape([1, 2, 3, 4, 5, 6], [2, 3])
   call one(a)
   call two(b)
   call explicit(a)
   call assumed_shape(a)
   if (which(b, 0) /= 2) error stop "rank-2 actual"
contains
   subroutine one(x)
      integer(c_int), intent(in) :: x(*)
      integer(c_int) :: k, r
      if (which(x, 3) /= -1) error stop "rank-1 assumed-size: RANK (*)"
      call which_c(x, 3, k)
      if (k /= -1) error stop "rank-1 assumed-size: bind(c) RANK (*)"
      call rank_of(x, r)
      if (r /= 1) error stop "rank-1 assumed-size: bind(c) type(*) rank"
   end subroutine

   subroutine two(x)
      integer(c_int), intent(in) :: x(2, *)
      integer(c_int) :: r
      if (which(x, 6) /= -1) error stop "rank-2 assumed-size: RANK (*)"
      call rank_of(x, r)
      if (r /= 2) error stop "rank-2 assumed-size: bind(c) type(*) rank"
      call first_extent(x)
   end subroutine

   subroutine first_extent(x)
      integer(c_int), intent(in) :: x(..)
      if (rank(x) /= 2) error stop "rank-2 assumed-size: rank"
      if (size(x, 1) /= 2) error stop "rank-2 assumed-size: size(x, 1)"
      if (ubound(x, 1) /= 2) error stop "rank-2 assumed-size: ubound(x, 1)"
   end subroutine

   subroutine explicit(x)
      integer(c_int), intent(in) :: x(3)
      integer(c_int) :: k
      if (which(x, 0) /= 1) error stop "explicit-shape: RANK (1)"
      call which_c(x, 0, k)
      if (k /= 1) error stop "explicit-shape: bind(c) RANK (1)"
   end subroutine

   subroutine assumed_shape(x)
      integer(c_int), intent(in) :: x(:)
      if (which(x, 0) /= 1) error stop "assumed-shape: RANK (1)"
   end subroutine
end program
