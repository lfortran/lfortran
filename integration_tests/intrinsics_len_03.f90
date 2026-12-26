! LEN of an array element does not evaluate its argument: the length is the one
! of the array, and the subscripts are not checked. Some subscripts below are out
! of bounds on purpose. That is not conforming, but GFortran accepts it too (also
! with -fcheck=all), and existing libraries depend on it.
module intrinsics_len_03_mod
implicit none
type :: names
    character(len=:), allocatable :: s(:)
end type
contains

! Lengths in the declarations of local variables, element k is out of bounds
subroutine frame(words, k)
character(len=*), intent(in) :: words(:)
integer, intent(in) :: k
character(len=len(words(k))+2) :: boxed
integer :: column(2*len(words(k)))
integer :: w
if (len(boxed) /= 8 .or. size(column) /= 12) error stop 1
do w = 1, size(words)
    boxed = "<" // words(w) // ">"
    if (boxed(2:len(words(k))+1) /= words(w)) error stop 2
    if (boxed(len(words(k))+2:) /= ">") error stop 3
end do
end subroutine

! The same for an allocatable dummy argument
integer function total(stock, k)
character(len=*), allocatable, intent(in) :: stock(:)
integer, intent(in) :: k
logical :: used(len(stock(k)), size(stock))
used = .true.
total = count(used)
if (len(stock(k)) /= 11) error stop 4
end function

subroutine lengths(a, b, c, n)
character(len=*), intent(in) :: a(:), b(2, *)
integer, intent(in) :: n
character(len=n), intent(in) :: c(n)
integer, parameter :: i8 = selected_int_kind(18)
if (len(a(n)) /= 4) error stop 5
if (len(a(1)) /= 4) error stop 6
if (len(b(n, n)) /= 6) error stop 7
if (len(c(n+1)) /= n) error stop 8
if (len(a(n), kind=i8) /= 4_i8) error stop 9
if (len(a(1)(2:n)) /= n-1) error stop 10
end subroutine

subroutine empty(a)
character(len=*), intent(in) :: a(:)
if (size(a) /= 0) error stop 11
if (len(a(1)) /= 5) error stop 12
end subroutine
end module

program intrinsics_len_03
use intrinsics_len_03_mod
implicit none
character(len=11), allocatable :: v(:)
character(len=:), allocatable :: d(:)
character(len=:), pointer :: p(:)
character(len=5) :: e(0)
type(names) :: t
integer :: n
n = 0
call frame(["copper", "nickel", "silver", "indium"], n)
allocate(v(5))
v = "zinc"
if (total(v, n-3) /= 55) error stop 17
call lengths(["abcd", "efgh"], reshape(["123456", "abcdef"], [2, 1]), &
    ["xyz", "uvw", "rst"], 3)
call empty(e)
allocate(character(len=7) :: d(2))
if (len(d(n)) /= 7) error stop 13
if (len(d([1, 2])) /= 7) error stop 16
allocate(character(len=8) :: t%s(2))
if (len(t%s(1)) /= 8) error stop 14
allocate(character(len=6) :: p(2:3))
if (len(p(n)) /= 6) error stop 15
deallocate(p)
print *, "ok"
end program
