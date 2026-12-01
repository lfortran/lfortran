! A substring of a character component of an array of derived-type objects
! is an array, which can be the selector of an ASSOCIATE construct and be
! defined through the associate name
program derived_types_263
implicit none
type :: t
    character(len=3) :: chr
    integer :: n
end type
type(t) :: x(3), y(2, 2)
type(t), allocatable :: z(:)
character(len=1) :: s(3)
integer :: i, j

x%chr = "abc"
x%n = [1, 2, 3]
if (size(x%chr(2:2)) /= 3) error stop 1
if (len(x%chr(2:2)) /= 1) error stop 2
if (any(x%chr(2:2) /= "b")) error stop 3
s = x%chr(2:3)
if (any(s /= "b")) error stop 4
x(2)%chr = "xyz"
s = x%chr(3:3)
if (s(1) /= "c" .or. s(2) /= "z" .or. s(3) /= "c") error stop 5
if (any(x(1:3:2)%chr(1:1) /= "a")) error stop 6
i = 2
j = 3
if (any(x%chr(i:j) /= ["bc", "yz", "bc"])) error stop 7
x%chr(1:1) = "#"
if (any(x%chr /= ["#bc", "#yz", "#bc"])) error stop 8

x%chr = "abc"
associate (mid => x%chr(2:2))
    if (size(mid) /= 3) error stop 9
    if (any(mid /= "b")) error stop 10
    mid = "#"
end associate
if (any(x%chr /= "a#c")) error stop 11
if (any(x%n /= [1, 2, 3])) error stop 12

y%chr = "pqr"
associate (tail => y%chr(2:3))
    tail(1, 2) = "12"
    tail(2, :) = "34"
end associate
if (y(1, 1)%chr /= "pqr") error stop 13
if (y(1, 2)%chr /= "p12") error stop 14
if (y(2, 1)%chr /= "p34" .or. y(2, 2)%chr /= "p34") error stop 15
allocate(z(4))
z%chr = "abc"
z(3)%chr = "xyz"
call check(z%chr(2:3), 4)
call check(z(2:4)%chr(1:2), 3)
z(2:3)%chr(3:3) = "#"
if (any(z%chr /= ["abc", "ab#", "xy#", "abc"])) error stop 16
associate (head => z(3:4)%chr(1:1))
    if (size(head) /= 2) error stop 17
    head = "*"
end associate
if (any(z%chr /= ["abc", "ab#", "*y#", "*bc"])) error stop 18
print *, "ok"
contains
subroutine check(a, n)
    character(len=*), intent(in) :: a(:)
    integer, intent(in) :: n
    if (size(a) /= n) error stop 19
    if (len(a) /= 2) error stop 20
end subroutine
end program
