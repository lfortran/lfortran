module read_137_m
   implicit none
contains
   subroutine read_assumed(u, a)
      integer, intent(in) :: u
      integer, intent(inout) :: a(0:)
      integer :: i
      read (u, *) (a(i), i=0, size(a) - 1)
   end subroutine read_assumed

   subroutine read_explicit(u, n, a)
      integer, intent(in) :: u, n
      integer, intent(inout) :: a(0:n-1)
      integer :: i
      read (u, *) (a(i), i=0, n - 1)
   end subroutine read_explicit

   subroutine read_alloc(u, n, a)
      integer, intent(in) :: u, n
      integer, allocatable, intent(inout) :: a(:)
      integer :: i
      allocate(a(0:n-1))
      read (u, *) (a(i), i=0, n - 1)
   end subroutine read_alloc

   subroutine read_logical(u, n, a)
      integer, intent(in) :: u, n
      logical, intent(inout) :: a(0:)
      integer :: i
      read (u, *) (a(i), i=0, n - 1)
   end subroutine read_logical

   subroutine read_internal(s, n, a)
      character(len=*), intent(in) :: s
      integer, intent(in) :: n
      real, intent(inout) :: a(-1:)
      integer :: i
      read (s, *) (a(i), i=0, n - 1)
   end subroutine read_internal
end module read_137_m

program read_137
   use read_137_m
   implicit none
   integer :: buf(0:5), u, n, i, loc(0:3)
   integer, allocatable :: b(:), c(:)
   integer, target :: t(0:5)
   integer, pointer :: p(:)
   logical :: l(0:3)
   real :: r(5)

   open (newunit=u, status="scratch")
   write (u, *) 10, 20, 30, 40
   write (u, *) 11, 21, 31, 41
   write (u, *) 1, 2, 3, 4, 5
   write (u, *) "T T"
   write (u, *) 6, 7
   write (u, *) 8, 9
   write (u, *) 12, 13
   rewind (u)

   buf = -1
   call read_assumed(u, buf(1:4))
   if (any(buf /= [-1, 10, 20, 30, 40, -1])) error stop 1

   buf = -1
   call read_explicit(u, 4, buf(1:4))
   if (any(buf /= [-1, 11, 21, 31, 41, -1])) error stop 2

   call read_alloc(u, 5, b)
   if (lbound(b, 1) /= 0) error stop 3
   if (any(b /= [1, 2, 3, 4, 5])) error stop 4

   l = .false.
   call read_logical(u, 2, l(1:3))
   if (any(l .neqv. [.false., .true., .true., .false.])) error stop 5

   n = 2
   loc = -1
   read (u, *) (loc(i), i=0, n - 1)
   if (any(loc /= [6, 7, -1, -1])) error stop 6

   allocate(c(0:3))
   c = -1
   read (u, *) (c(i), i=1, n)
   if (any(c /= [-1, 8, 9, -1])) error stop 7

   t = -1
   p(-2:) => t
   read (u, *) (p(i), i=0, n - 1)
   if (any(t /= [-1, -1, 12, 13, -1, -1])) error stop 8
   close (u)

   r = -1
   call read_internal("1.5 2.5", 2, r(2:5))
   if (any(r /= [-1.0, -1.0, 1.5, 2.5, -1.0])) error stop 9

   print *, "ok"
end program read_137
