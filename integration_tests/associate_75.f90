! An associate name whose selector is a component with a vector subscript is
! not definable, so the end of the construct must not change the selector
module associate_75_mod
implicit none
type :: inner
    integer :: c(4)
end type
type :: outer
    type(inner) :: in(2)
    integer :: c(4)
    integer :: m(3, 3)
    real(8), allocatable :: r(:)
    character(3) :: s(3)
end type
contains
subroutine dummy(o, idx)
type(outer), intent(inout) :: o
integer, intent(in) :: idx(:)
associate (w => o%c(idx))
    o%c = o%c + 1
    if (any(w /= [2, 4, 2])) error stop 1
end associate
if (any(o%c /= [2, 3, 4, 5])) error stop 2
end subroutine
end module

program associate_75
use associate_75_mod
implicit none
type(outer) :: o
type(inner) :: x(3)
integer :: idx(2), k

o%c = [1, 2, 3, 4]
associate (w => o%c([3, 1]))
    o%c = 10*o%c
    if (any(w /= [3, 1])) error stop 3
end associate
if (any(o%c /= [10, 20, 30, 40])) error stop 4

o%c = [1, 2, 3, 4]
call dummy(o, [2, 4, 2])

! The vector subscript itself changes
idx = [3, 1]
o%c = [1, 2, 3, 4]
associate (w => o%c(idx))
    idx = [2, 4]
    o%c(1) = 7
    if (any(w /= [3, 1])) error stop 5
end associate
if (any(o%c /= [7, 2, 3, 4])) error stop 6

! A component of a component, of an allocatable type, and of rank two
o%in(2)%c = [1, 2, 3, 4]
associate (w => o%in(2)%c([4, 2]))
    o%in(2)%c = 0
    if (sum(w) /= 6) error stop 7
end associate
if (any(o%in(2)%c /= 0)) error stop 8
allocate(o%r(4))
o%r = [1, 2, 3, 4]
associate (w => o%r([4, 1]))
    o%r = o%r + 0.5_8
    if (abs(w(1) - 4) > 1e-12_8) error stop 9
end associate
if (any(abs(o%r - [1.5_8, 2.5_8, 3.5_8, 4.5_8]) > 1e-12_8)) error stop 10
idx = [3, 1]
o%m = reshape([(k, k = 1, 9)], [3, 3])
associate (w => o%m(idx, 2))
    o%m = -o%m
    if (any(w /= [6, 4])) error stop 11
end associate
if (any(o%m /= reshape([(-k, k = 1, 9)], [3, 3]))) error stop 12
o%s = ["abc", "def", "ghi"]
associate (w => o%s([3, 1]))
    o%s = "xyz"
    if (w(1) /= "ghi" .or. w(2) /= "abc") error stop 13
end associate
if (any(o%s /= "xyz")) error stop 14

! A definable selector is still changed through its associate name
do k = 1, 3
    x(k)%c = k
end do
associate (w => x%c(2))
    w = w*10
end associate
if (any(x%c(2) /= [10, 20, 30])) error stop 15
if (any(x%c(1) /= [1, 2, 3])) error stop 16
end program
