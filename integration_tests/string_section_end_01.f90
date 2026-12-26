! The omitted last position of a substring is the length that the string got
! on entry, not the present value of the variable that gave it.
! Not run with GFortran: it uses the changed value here, although its
! `len(t)` stays 6.
program string_section_end_01
implicit none
integer :: n
n = 6
call s(n)
contains
subroutine s(n)
integer, intent(inout) :: n
character(n) :: t, a(2)
character(:), allocatable :: d
t = "abcdef"
a = t
n = 3
if (len(t) /= 6) error stop
if (len(t(2:)) /= 5) error stop
if (t(2:) /= "bcdef") error stop
if (len(a(1)(2:)) /= 5) error stop
if (a(1)(2:) /= "bcdef") error stop
if (len(a(:)(2:)) /= 5) error stop
if (any(a(:)(2:) /= "bcdef")) error stop
d = t(2:) // "x"
if (len(d) /= 6) error stop
if (d /= "bcdefx") error stop
print *, d
end subroutine
end program
