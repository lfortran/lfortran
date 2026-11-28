module assumed_rank_37_mod
   ! An assumed-size array passed to an assumed-rank dummy. The dummy has the
   ! rank of the actual argument, and the extent of its last dimension is -1
   ! (F2018 8.5.8.7).
   implicit none
   type :: assumed_rank_37_t
      integer :: i
   end type
contains
   subroutine check(b, r, shp)
      integer, intent(in) :: b(..)
      integer, intent(in) :: r, shp(:)
      if (rank(b) /= r) error stop "rank(b)"
      if (size(shape(b)) /= r) error stop "size(shape(b))"
      if (any(shape(b) /= shp)) error stop "shape(b)"
      if (size(b) /= product(shp)) error stop "size(b)"
      if (size(b, r) /= -1) error stop "size(b, r)"
      if (any(lbound(b) /= 1)) error stop "lbound(b)"
      if (any(ubound(b) /= shp)) error stop "ubound(b)"
      if (ubound(b, r) /= -1) error stop "ubound(b, r)"
      if (r > 1) then
         if (size(b, 1) /= shp(1)) error stop "size(b, 1)"
      end if
      if (.not. is_contiguous(b)) error stop "is_contiguous(b)"
      call check_again(b, r, shp)
   end subroutine

   ! The dummy passed on to another assumed-rank dummy.
   subroutine check_again(b, r, shp)
      integer, intent(in) :: b(..)
      integer, intent(in) :: r, shp(:)
      if (rank(b) /= r) error stop "passed on: rank(b)"
      if (any(shape(b) /= shp)) error stop "passed on: shape(b)"
   end subroutine

   integer function rank_of(b)
      integer, intent(in) :: b(..)
      rank_of = rank(b)
   end function

   subroutine check_optional(r, b)
      integer, intent(in) :: r
      integer, intent(in), optional :: b(..)
      if (present(b)) then
         if (rank(b) /= r) error stop "optional: rank(b)"
         if (size(b, r) /= -1) error stop "optional: size(b, r)"
      else
         if (r /= -1) error stop "optional: absent"
      end if
   end subroutine

   subroutine check_real(b)
      real, intent(inout) :: b(..)
      if (rank(b) /= 3) error stop "real: rank(b)"
      if (any(shape(b) /= [3, 2, -1])) error stop "real: shape(b)"
   end subroutine

   subroutine check_character(b, r)
      character(*), intent(in) :: b(..)
      integer, intent(in) :: r
      if (rank(b) /= r) error stop "character: rank(b)"
      if (len(b) /= 3) error stop "character: len(b)"
      if (size(b, r) /= -1) error stop "character: size(b, r)"
   end subroutine

   subroutine check_type(b)
      type(assumed_rank_37_t), intent(in) :: b(..)
      if (rank(b) /= 1) error stop "type: rank(b)"
      if (any(shape(b) /= [-1])) error stop "type: shape(b)"
   end subroutine

   subroutine check_class(b, r)
      class(*), intent(in) :: b(..)
      integer, intent(in) :: r
      if (rank(b) /= r) error stop "class(*): rank(b)"
      if (size(b, r) /= -1) error stop "class(*): size(b, r)"
   end subroutine

   subroutine rank_2(a)
      integer, intent(in) :: a(2, *)
      call check(a, 2, [2, -1])
      if (rank_of(a) /= 2) error stop "rank_of(a(2, *))"
      call check_optional(2, a)
      call check_optional(-1)
      call check_class(a, 2)
   end subroutine

   subroutine rank_1(a)
      integer, intent(in) :: a(*)
      call check(a, 1, [-1])
      if (rank_of(a) /= 1) error stop "rank_of(a(*))"
      call check_class(a, 1)
   end subroutine

   subroutine rank_2_n(n, a)
      integer, intent(in) :: n
      integer, intent(in) :: a(n, *)
      call check(a, 2, [n, -1])
   end subroutine

   subroutine rank_3_real(a)
      real, intent(inout) :: a(3, 2, *)
      call check_real(a)
      call check_class(a, 3)
   end subroutine

   subroutine rank_1_character(a)
      character(*), intent(in) :: a(*)
      call check_character(a, 1)
   end subroutine

   subroutine rank_2_character(a)
      character(3), intent(in) :: a(2, *)
      call check_character(a, 2)
   end subroutine

   subroutine rank_1_type(a)
      type(assumed_rank_37_t), intent(in) :: a(*)
      call check_type(a)
   end subroutine
end module

program assumed_rank_37
   use assumed_rank_37_mod
   implicit none
   integer :: x(2, 3)
   real :: r(3, 2, 2)
   character(3) :: c(4)
   type(assumed_rank_37_t) :: t(3)
   x = reshape([1, 2, 3, 4, 5, 6], [2, 3])
   r = 1.0
   c = "abc"
   t = assumed_rank_37_t(1)
   call rank_2(x)
   call rank_1(x)
   call rank_2_n(2, x)
   call rank_2_n(3, x)
   call rank_3_real(r)
   call rank_1_character(c)
   call rank_2_character(c)
   call rank_1_type(t)
   print *, "ok"
end program
