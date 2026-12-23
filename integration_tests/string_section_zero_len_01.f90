! A substring whose first position is past its last one has length zero, also
! when the difference is more than one, in every expression that uses its
! length.
module string_section_zero_len_01_mod
implicit none
contains
integer function length(x)
    character(*), intent(in) :: x
    length = len(x)
end function
function between(string, s, e) result(r)
    character(*), intent(in) :: string
    integer, intent(in) :: s, e
    character(:), allocatable :: r
    r = "<" // string(s:e) // ">"
end function
end module

program string_section_zero_len_01
use string_section_zero_len_01_mod
implicit none
character(20) :: a = "abcdefghijklmnopqrst"
character(20) :: v(2)
character(:), allocatable :: r
integer :: s, e
v = a
s = 9
e = 3
if (len(a(s:e)) /= 0) error stop
if (len(a(s:e) // "xy") /= 2) error stop
if (len(a(1:10) // a(s:e)) /= 10) error stop
r = a(1:10) // a(s:e)
if (len(r) /= 10) error stop
if (r /= "abcdefghij") error stop
r = a(s:e) // a(1:2)
if (len(r) /= 2) error stop
if (r /= "ab") error stop
r = a(s:e) // a(s:e)
if (len(r) /= 0) error stop
if (length(a(s:e)) /= 0) error stop
if (length(a(s:e) // a(1:3)) /= 3) error stop
if (length(v(2)(s:e) // a(1:3)) /= 3) error stop
if (length("0123456789"(s:e) // a(1:3)) /= 3) error stop
if (between(a, s, e) /= "<>") error stop
if (between(a, 4, 5) /= "<de>") error stop
if (length(repeat(a(s:e), 2) // "x") /= 1) error stop
! both bounds beyond the string
s = 25
e = 20
r = a(1:2) // a(s:e)
if (len(r) /= 2) error stop
if (r /= "ab") error stop
e = -5
r = a(1:2) // a(:e) // v(1)(:e) // "z"
if (r /= "abz") error stop
if (len(r) /= 3) error stop
print *, r
end program
