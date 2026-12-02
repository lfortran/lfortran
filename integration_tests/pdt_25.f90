! Array constructors with a derived-type-spec of an ordinary derived type and
! of a parameterized derived type with kind type parameters
module pdt_25_mod
implicit none

type :: pt(k)
    integer, kind :: k = 4
    real(k) :: x
end type

type :: plain
    integer :: v
end type

end module

program pdt_25
use pdt_25_mod
implicit none
type(pt(8)) :: a, b
type(pt) :: c
type(pt(8)), allocatable :: arr(:)
type(pt), allocatable :: arr4(:)
type(plain) :: p, q
type(plain), allocatable :: parr(:)
integer :: i

a%x = 1
b%x = 2
c%x = 3
p%v = 5
q%v = 6

parr = [plain :: p, q]
if (size(parr) /= 2 .or. parr(1)%v /= 5 .or. parr(2)%v /= 6) error stop 1
parr = [plain :: p, plain(7)]
if (size(parr) /= 2 .or. parr(2)%v /= 7) error stop 2

arr = [pt(8) :: a, b]
if (size(arr) /= 2) error stop 3
if (arr(1)%x /= 1 .or. arr(2)%x /= 2) error stop 4
if (kind(arr(1)%x) /= 8) error stop 5
arr = [pt(k=8) :: b, a, b]
if (size(arr) /= 3 .or. arr(2)%x /= 1 .or. arr(3)%x /= 2) error stop 6
arr = [pt(8) :: (a, i = 1, 4)]
if (size(arr) /= 4 .or. arr(4)%x /= 1) error stop 7
arr = [pt(8) ::]
if (size(arr) /= 0) error stop 8

arr4 = [pt :: c, c]
if (size(arr4) /= 2 .or. arr4(1)%x /= 3) error stop 9
arr4 = [pt(4) :: c]
if (size(arr4) /= 1 .or. kind(arr4(1)%x) /= 4) error stop 10
print *, "ok"
end program
