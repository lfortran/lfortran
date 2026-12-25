! TRANSFER to a character array whose length is not a constant, where the target
! of the assignment overlaps SOURCE or is reallocated.
module transfer_char_mold_04_mod
implicit none
type :: page
    character(len=6) :: words(3)
end type
contains

subroutine reset(a)
character(len=*), intent(out) :: a(:)
character(len=*), parameter :: digits = "123456789abcdefghi"
integer :: i
do i = 1, size(a)
    a(i) = digits(6*(i-1)+1:6*i)
end do
end subroutine

subroutine overlap(a, pairs, n)
character(len=*), intent(inout), target :: a(:)
character(len=*), intent(in) :: pairs(:)
integer, intent(in) :: n
character(len=:), pointer :: q(:)
type(page) :: p
! a substring, an element and a section of the target
call reset(a)
a(1:2) = transfer(a(1)(1:n), pairs)
if (any(a /= ["12    ", "34    ", "defghi"])) error stop 1
call reset(a)
a = transfer(a(2), pairs)
if (any(a /= ["78    ", "9a    ", "bc    "])) error stop 2
call reset(a)
a(2:3) = transfer(a(1:2), a)
if (any(a /= ["123456", "123456", "789abc"])) error stop 3
! through a pointer, an associate name and a component
call reset(a)
q => a
a(1:2) = transfer(q(1)(2:n+1), pairs)
if (any(a /= ["23    ", "45    ", "defghi"])) error stop 4
call reset(a)
associate (y => a)
    y(1:2) = transfer(a(1)(1:n), pairs)
end associate
if (any(a /= ["12    ", "34    ", "defghi"])) error stop 5
call reset(p%words)
p%words(1:2) = transfer(p%words(1)(3:n+2), pairs)
if (any(p%words /= ["34    ", "56    ", "defghi"])) error stop 6
end subroutine

subroutine reallocated(pairs, n)
character(len=*), intent(in) :: pairs(:)
integer, intent(in) :: n
character(len=6), allocatable :: r(:)
allocate(r(3))
call reset(r)
r = transfer(r(3)(1:n), pairs)
if (size(r) /= 2) error stop 7
if (any(r /= ["de    ", "fg    "])) error stop 8
deallocate(r)
allocate(r(3))
call reset(r)
r = transfer(r(1:2), pairs)
if (size(r) /= 6) error stop 9
if (any(r /= ["12    ", "34    ", "56    ", "78    ", "9a    ", "bc    "])) error stop 10
deallocate(r)
allocate(r(1))
call reset(r)
r = transfer(r(1), pairs)
if (size(r) /= 3) error stop 11
if (any(r /= ["12    ", "34    ", "56    "])) error stop 12
end subroutine
end module

program transfer_char_mold_04
use transfer_char_mold_04_mod
implicit none
character(len=6) :: a(3)
character(len=2) :: pairs(1) = "--"
call overlap(a, pairs, 4)
call reallocated(pairs, 4)
print *, "ok"
end program
