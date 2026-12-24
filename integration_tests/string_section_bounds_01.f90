! Allocatable and pointer bounds of a substring, and functions with side
! effects in the bounds, which are called once where only the characters of
! the substring are used.
module string_section_bounds_01_mod
implicit none
integer :: cnt = 0
contains
integer function next()
    cnt = cnt + 1
    next = cnt
end function
integer function f(i)
    integer, intent(in) :: i
    cnt = cnt + 1
    f = i
end function
subroutine check(x, expected)
    character(*), intent(in) :: x, expected
    if (len(x) /= len(expected)) error stop
    if (x /= expected) error stop
end subroutine
end module

program string_section_bounds_01
use string_section_bounds_01_mod
implicit none
character(6) :: s = "uvwxyz", v(2)
character(:), allocatable :: r
integer, allocatable :: ia, ja
integer, pointer :: ip, jp
v = s
allocate(ia, ja, ip, jp)
ia = 3; ja = 4; ip = 3; jp = 4
call check(s(ia:) // "x", "wxyzx")
call check(s(ip:) // "x", "wxyzx")
call check(s(:ja) // "x", "uvwxx")
call check(s(:jp) // "x", "uvwxx")
call check(s(ia:ja) // "x", "wxx")
call check(s(ip:jp) // "x", "wxx")
call check(v(1)(ia:) // s(ip:), "wxyzwxyz")
if (len(v(:)(ia:ja)) /= 2) error stop
if (any(v(:)(ia:ja) /= "wx")) error stop
print *, v(:)(ia:ja), v(:)(ip:jp)
r = s(ja+2:ia) // "x"
call check(r, "x")

cnt = 0
r = s(next():3)
call check(r, "uvw")
if (cnt /= 1) error stop
cnt = 0
r = s(f(2):f(4))
call check(r, "vwx")
if (cnt /= 2) error stop
cnt = 0
call check(s(f(2):f(4)), "vwx")
if (cnt /= 2) error stop
cnt = 0
r = trim(s(f(2):f(4)))
call check(r, "vwx")
if (cnt /= 2) error stop
cnt = 0
if (s(f(2):f(4)) /= "vwx") error stop
if (cnt /= 2) error stop
print *, r
deallocate(ip, jp)
end program
