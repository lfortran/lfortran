module substring_function_assign_01_mod
implicit none

type :: base
    integer :: before = 1
    character(6) :: c = "abcdef"
end type

type, extends(base) :: item
    integer :: after = 2
end type

! The component is not inherited here
type :: plain
    character(6) :: c = "abcdef"
end type

contains

function pairs() result(r)
character(2) :: r(3)
r = ["12", "34", "56"]
end function

function table() result(r)
character(2) :: r(2, 2)
r = reshape(["12", "34", "56", "78"], [2, 2])
end function

function swapped(s) result(r)
character(*), intent(in) :: s(:)
character(len(s)) :: r(size(s))
integer :: i
do i = 1, size(s)
    r(i) = s(size(s) + 1 - i)
end do
end function

subroutine check(a, expected)
type(item), intent(in) :: a(:)
character(6), intent(in) :: expected(:)
integer :: i
if (size(a) /= size(expected)) error stop "size"
do i = 1, size(a)
    if (a(i)%c /= expected(i)) error stop "value"
    if (a(i)%before /= 1 .or. a(i)%after /= 2) error stop "neighbour"
end do
end subroutine

subroutine assign_dummy(a, i, j)
type(item), intent(inout) :: a(:)
integer, intent(in) :: i, j
a%c(i:j) = pairs()
end subroutine

end module

program substring_function_assign_01
! The result of an array function assigned to the substrings of a character
! component of the elements of an array, which are not contiguous
use substring_function_assign_01_mod
implicit none
type(item) :: a(3), b(5), m(2, 2)
type(item), allocatable :: h(:)
type(plain) :: p(3)

! A character component of every element
call check(a, ["abcdef", "abcdef", "abcdef"])
a%c(2:3) = pairs()
call check(a, ["a12def", "a34def", "a56def"])
a%c(5:) = pairs()
call check(a, ["a12d12", "a34d34", "a56d56"])

! A substring of another length than the result
a%c(1:1) = pairs()
call check(a, ["112d12", "334d34", "556d56"])
a%c(2:5) = pairs()
call check(a, ["112  2", "334  4", "556  6"])

p%c(2:3) = pairs()
if (any(p%c /= ["a12def", "a34def", "a56def"])) error stop "plain"

! A component of an allocatable array, and of a section
allocate(h(3))
h%c(2:3) = pairs()
call check(h, ["a12def", "a34def", "a56def"])
b(1:5:2)%c(2:3) = pairs()
call check(b, ["a12def", "abcdef", "a34def", "abcdef", "a56def"])

! An argument of the function shares the storage of the left side
a%c = "abcdef"
a%c(2:3) = pairs()
a%c(2:3) = swapped(a%c(2:3))
call check(a, ["a56def", "a34def", "a12def"])
a%c(2:3) = swapped(a%c(5:6))
call check(a, ["aefdef", "aefdef", "aefdef"])

! Two dimensions
m%c(2:3) = table()
if (any(m%c /= reshape(["a12def", "a34def", "a56def", "a78def"], [2, 2]))) error stop "rank 2"

! Dummy arguments, with substring bounds known only at run time
a%c = "abcdef"
call assign_dummy(a, 3, 4)
call check(a, ["ab12ef", "ab34ef", "ab56ef"])
end program
