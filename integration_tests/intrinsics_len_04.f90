! LEN of an element of a character array whose length is not a constant: the
! length of the array.
! The elements have no trailing blanks, because the C backend drops them.
module intrinsics_len_04_mod
implicit none
type :: names
    character(len=:), allocatable :: c(:)
end type
contains

subroutine dummy(p)
character(len=:), allocatable, intent(in) :: p(:)
if (len(p(1)) /= 12) error stop 1
if (len(p) /= 12) error stop 2
end subroutine

subroutine assumed_shape(p, n)
character(len=*), intent(in) :: p(:)
integer, intent(in) :: n
if (len(p(2)) /= n) error stop 8
if (len(p) /= n) error stop 9
end subroutine

subroutine assumed_size(p, n)
character(len=*), intent(in) :: p(*)
integer, intent(in) :: n
if (len(p(2)) /= n) error stop 10
if (len(p) /= n) error stop 11
end subroutine

subroutine explicit_shape(p, m, n)
integer, intent(in) :: m, n
character(len=*), intent(in) :: p(m)
if (len(p(2)) /= n) error stop 12
if (len(p) /= n) error stop 13
call assumed_shape(p, n)
end subroutine

! Without a hidden length: the C backend reads it from the elements
subroutine descriptor(p, n) bind(c)
character(len=*), intent(in) :: p(:)
integer, intent(in) :: n
if (len(p(2)) /= n) error stop 14
if (len(p) /= n) error stop 15
end subroutine
end module

program intrinsics_len_04
use intrinsics_len_04_mod
implicit none
character(len=:), allocatable :: d(:), e(:,:)
character(len=3) :: f(2)
type(names) :: x
integer :: i
allocate(character(len=12) :: d(3))
! only one element has a value yet
d(2) = "abcdefghijkl"
if (len(d(2)) /= 12) error stop 3
d(1) = "ABCDEFGHIJKL"
d(3) = "mnopqrstuvwx"
do i = 1, 3
    if (len(d(i)) /= 12) error stop 4
end do
if (len(d) /= 12) error stop 5
call dummy(d)
call assumed_shape(d, 12)
call assumed_size(d, 12)
call explicit_shape(d, 3, 12)
f(1) = "abc"
f(2) = "def"
call assumed_shape(f, 3)
call assumed_size(f, 3)
call explicit_shape(f, 2, 3)
call descriptor(f, 3)
allocate(character(len=8) :: x%c(2))
x%c(1) = "abcdefgh"
x%c(2) = "ABCDEFGH"
if (len(x%c(2)) /= 8) error stop 6
allocate(character(len=5) :: e(2,2))
e(1,1) = "abcde"
e(2,1) = "fghij"
e(1,2) = "klmno"
e(2,2) = "pqrst"
if (len(e(2,1)) /= 5) error stop 7
print *, "ok"
end program
