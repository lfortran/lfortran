! An elemental procedure that defines operator(//) is applied to each element
! of its array operands.
module operator_overloading_57_mod
implicit none
type :: str
    character(1), allocatable :: c(:)
end type
type :: num
    integer :: i = 0
contains
    procedure :: join
    generic :: operator(//) => join
end type
interface operator(//)
    module procedure cat, cat_ch, ch_cat
end interface
contains
elemental function cat(a, b) result(r)
    type(str), intent(in) :: a, b
    type(str) :: r
    allocate(r%c(size(a%c) + size(b%c)))
    r%c(:size(a%c)) = a%c
    r%c(size(a%c)+1:) = b%c
end function
elemental function make(s) result(r)
    character(*), intent(in) :: s
    type(str) :: r
    integer :: i
    allocate(r%c(len(s)))
    do i = 1, len(s)
        r%c(i) = s(i:i)
    end do
end function
elemental function cat_ch(a, b) result(r)
    type(str), intent(in) :: a
    character(*), intent(in) :: b
    type(str) :: r
    r = cat(a, make(b))
end function
elemental function ch_cat(a, b) result(r)
    character(*), intent(in) :: a
    type(str), intent(in) :: b
    type(str) :: r
    r = cat(make(a), b)
end function
elemental function join(a, b) result(r)
    class(num), intent(in) :: a
    integer, intent(in) :: b
    integer :: r
    r = 10*a%i + b
end function
subroutine check(s, expected)
    type(str), intent(in) :: s
    character(*), intent(in) :: expected
    integer :: i
    if (size(s%c) /= len(expected)) error stop
    do i = 1, len(expected)
        if (s%c(i) /= expected(i:i)) error stop
    end do
end subroutine
end module

program operator_overloading_57
use operator_overloading_57_mod
implicit none
type(str) :: a(2, 2), b(2, 2), c(2, 2), s
type(num) :: n(3)
integer :: k(3)
a = make(reshape(["11", "21", "12", "22"], [2, 2]))
b = make(reshape(["a", "b", "c", "d"], [2, 2]))
c = a // b
call check(c(1, 1), "11a")
call check(c(2, 1), "21b")
call check(c(1, 2), "12c")
call check(c(2, 2), "22d")
s = make("xy")
c = s // b
call check(c(1, 1), "xya")
call check(c(2, 2), "xyd")
c = a // s
call check(c(2, 1), "21xy")
c = a // "-"
call check(c(1, 2), "12-")
c = "+" // a // b
call check(c(2, 1), "+21b")
call check(c(1, 2), "+12c")
if (size(a // b) /= 4) error stop
n%i = [1, 2, 3]
k = n // [4, 5, 6]
if (any(k /= [14, 25, 36])) error stop
k = n // 7
if (any(k /= [17, 27, 37])) error stop
print *, k
end program
