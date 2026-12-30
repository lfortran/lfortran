module character_reshape_05_mod
implicit none
contains

! `len` in the length of a local variable, with a source of explicit shape
subroutine explicit_shape(c, m)
    integer, intent(in) :: m
    character(*), intent(in) :: c(4)
    character(len(reshape(c, [2, 2]))) :: a
    character(len(reshape(c, [2, 2], order=[2, 1]))) :: b
    character(len(reshape(c, [m, 3], pad=c))) :: d
    character(len(reshape(reshape(c, [2, 2]), [m])) + 1) :: e
    integer :: f(len(reshape(c, [m, 1])))
    integer :: g(storage_size(reshape(c, [2, 2])))
    if (len(a) /= 3) error stop 1
    if (len(b) /= 3) error stop 2
    if (len(d) /= 3) error stop 3
    if (len(e) /= 4) error stop 4
    if (size(f) /= 3) error stop 5
    if (size(g) /= 24) error stop 6
end subroutine

! The same with a source of assumed shape
subroutine assumed_shape(c, m)
    integer, intent(in) :: m
    character(*), intent(in) :: c(:)
    character(len(reshape(c, [2, 2]))) :: a
    character(len(reshape(c, [2, 2], order=[2, 1]))) :: b
    character(len(reshape(c, [m, 3], pad=c))) :: d
    character(len(reshape(reshape(c, [2, 2]), [m])) + 1) :: e
    integer :: f(len(reshape(c, [m, 1])))
    integer :: g(storage_size(reshape(c, [2, 2])))
    if (len(a) /= 3) error stop 11
    if (len(b) /= 3) error stop 12
    if (len(d) /= 3) error stop 13
    if (len(e) /= 4) error stop 14
    if (size(f) /= 3) error stop 15
    if (size(g) /= 24) error stop 16
end subroutine

! The other enquiry functions in the bounds of a local array
subroutine bounds(c, m)
    integer, intent(in) :: m
    character(*), intent(in) :: c(:)
    integer :: a(size(reshape(c, [m, 1])))
    integer :: b(size(reshape(c, [m, 1]), 1))
    integer :: d(lbound(reshape(c, [m, 1]), 1):5)
    integer :: e(ubound(reshape(c, [1, m]), 2))
    integer :: f(sum(shape(reshape(c, [m, 1]))))
    integer :: g(sum(ubound(reshape(c, [m, 1]))))
    integer(kind(reshape(c, [m, 1]))) :: h
    integer :: i(ubound(reshape(c, [m, 1], order=[2, 1]), m - 3))
    integer :: j(lbound(reshape(c, [m, 1], order=[2, 1]), m - 3):5)
    integer :: k(size(reshape(c, [1, m], order=[2, 1]), m - 2))
    if (size(a) /= 4) error stop 21
    if (size(b) /= 4) error stop 22
    if (size(d) /= 5) error stop 23
    if (size(e) /= 4) error stop 24
    if (size(f) /= 5) error stop 25
    if (size(g) /= 5) error stop 26
    if (kind(h) /= 1) error stop 27
    if (size(i) /= 4) error stop 28
    if (size(j) /= 5) error stop 29
    if (size(k) /= 4) error stop 30
end subroutine

function first(c) result(r)
    character(*), intent(in) :: c(:)
    character(len(reshape(c, [2, 2], order=[2, 1]))) :: r
    character(len(c)) :: t(2, 2)
    t = reshape(c, [2, 2], order=[2, 1])
    r = t(1, 2)
end function

end module

program character_reshape_05
use character_reshape_05_mod
implicit none
character(3) :: c(4) = ["abc", "def", "ghi", "jkl"]
character(:), allocatable :: d(:)
integer :: s(2), m

m = 4
s = [1, 4]
call explicit_shape(c, m)
call assumed_shape(c, m)
call bounds(c, m)
if (len(first(c)) /= 3) error stop 33
if (first(c) /= "def") error stop 34

! In statements, with a source of deferred length
allocate(character(5) :: d(4))
d(:) = c
if (len(reshape(d, [2, 2])) /= 5) error stop 41
if (len(reshape(d, [2, 2], order=[2, 1])) /= 5) error stop 42
if (len(reshape(d, [m, 3], pad=d)) /= 5) error stop 43
if (len(reshape(reshape(d, [2, 2]), s)) /= 5) error stop 44
if (storage_size(reshape(d, s)) /= 40) error stop 45
if (size(reshape(d, s)) /= 4) error stop 46
if (size(reshape(d, s), 2) /= 4) error stop 47
if (any(lbound(reshape(d, s)) /= [1, 1])) error stop 48
if (any(ubound(reshape(d, s)) /= [1, 4])) error stop 49
if (ubound(reshape(d, s), m - 2) /= 4) error stop 50
end program
