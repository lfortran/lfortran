! TRANSFER to a character array whose length is not a constant: contents for
! character sources, SIZE, a function and an associate name as MOLD.
module transfer_char_mold_03_mod
implicit none
integer :: calls = 0
contains

function pattern(n) result(r)
integer, intent(in) :: n
character(len=n) :: r(2)
calls = calls + 1
r = "?"
end function

! The text of any sequence of elements
function joined(a) result(r)
character(len=*), intent(in) :: a(:)
character(len=len(a)*size(a)) :: r
integer :: i
do i = 1, size(a)
    r(len(a)*(i-1)+1:len(a)*i) = a(i)
end do
end function

subroutine from_text(line, rows, m)
character(len=*), intent(in) :: line, rows(:), m(:)
character(len=len(m)) :: q(4)
! a scalar source that fills all elements
q = transfer(line, q)
if (joined(q) /= line) error stop 1
! elements with another length than the ones of the source
if (size(transfer(rows, m)) /= 5) error stop 2
if (joined(transfer(rows, m)) /= "red  greenblue ") error stop 3
! more elements than MOLD has, a partial last element
if (size(transfer(line(:8), m)) /= 3) error stop 4
associate (r => transfer(line(:9), m))
    if (joined(r) /= line(:9)) error stop 5
end associate
if (size(transfer(line(1:0), m)) /= 0) error stop 6
if (len(transfer(line, m)) /= 3) error stop 7
end subroutine

subroutine with_size(bytes, line, m, n)
integer(1), intent(in) :: bytes(:)
character(len=*), intent(in) :: line, m(:)
integer, intent(in) :: n
if (size(transfer(bytes, m, 2)) /= 2) error stop 8
if (joined(transfer(bytes, m, 2)) /= "012345") error stop 9
if (joined(transfer(bytes, m, n)) /= "012") error stop 10
if (joined(transfer(line, m, n+1)) /= line(:6)) error stop 11
if (size(transfer(bytes, m, n-1)) /= 0) error stop 12
end subroutine

subroutine other_molds(bytes, m, d, n)
integer(1), intent(in) :: bytes(:)
character(len=*), intent(inout) :: m(:)
character(len=:), allocatable, intent(inout) :: d(:)
integer, intent(in) :: n
integer, pointer :: unused(:)
nullify(unused)
if (joined(transfer(bytes, pattern(n))) /= "0123456789AB") error stop 13
if (calls /= 1) error stop 14
if (size(transfer(bytes, pattern(n))) /= 3) error stop 15
if (calls > 2) error stop 16
associate (y => m)
    if (size(transfer(bytes, y)) /= 4) error stop 17
    if (joined(transfer(bytes, y)) /= "0123456789AB") error stop 18
end associate
if (joined(transfer("sunday  monday ", d)) /= "sunday  monday ") error stop 19
if (associated(unused)) error stop 20
end subroutine
end module

program transfer_char_mold_03
use transfer_char_mold_03_mod
implicit none
character(len=3) :: m(2) = "---"
character(len=:), allocatable :: d(:)
integer(1) :: bytes(12)
integer :: i
bytes = [(int(i, 1), i = 48, 57), 65_1, 66_1]
allocate(character(len=5) :: d(1))
d = "+"
call from_text("abcdefghijkl", ["red  ", "green", "blue "], m)
call with_size(bytes, "uvwxyz", m, 1)
call other_molds(bytes, m, d, 4)
print *, "ok"
end program
