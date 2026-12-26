! Unformatted and list-directed READ with (a(i), i=1,n), whose subscripts are
! checked: loops that do not run, items that were not read, and with
! --legacy-array-sections a dummy array with the last dimension 1. A function
! in the designator is called once per element.
module read_implied_do_bounds_01_m
implicit none
type :: t
    integer :: v(3) = 0
end type
integer :: calls = 0
contains
    integer function next()
        calls = calls + 1
        next = calls
    end function
end module

program read_implied_do_bounds_01
use read_implied_do_bounds_01_m, only: t, calls, next
implicit none
integer :: u, i, n, stat, a(4), b(2:4)
type(t) :: x(3)
character(5) :: line
open(newunit=u, status="scratch", form="unformatted")
write(u) 1, 2, 3, 4
write(u) 0, 7
write(u) 3, 5, 6, 7
write(u) 100
rewind(u)
a = 0
call read_legacy(u, 4, a)
if (any(a /= [1, 2, 3, 4])) error stop
! the loop does not run
i = 0
read(u) n, (a(i), i=9,8+n), a(1)
if (n /= 0 .or. i /= 9 .or. any(a /= [7, 2, 3, 4])) error stop
read(u) n, (b(i), i=2,n+1)
if (any(b /= [5, 6, 7]) .or. i /= 5) error stop
close(u)
! the item that gives the bound is not read
open(newunit=u, status="scratch")
write(u, "(a)") "x 1 2", "2 8 9"
rewind(u)
n = 100
read(u, *, iostat=stat) n, (a(i), i=1,n)
if (stat <= 0 .or. any(a /= [7, 2, 3, 4])) error stop
read(u, *) n, (a(i), i=1,n)
if (any(a /= [8, 9, 3, 4])) error stop
close(u)
! a function with a side effect in the designator
open(newunit=u, status="scratch", form="unformatted")
write(u) 7
write(u) 4, 5, 6
rewind(u)
n = 1
read(u) (x(next())%v(i), i=1,n)
if (calls /= 1 .or. x(1)%v(1) /= 7) error stop
n = 3
calls = 0
read(u) (x(next())%v(i), i=1,n)
if (calls /= 3 .or. x(1)%v(1) /= 4 .or. x(2)%v(2) /= 5 .or. x(3)%v(3) /= 6) error stop
close(u)
n = 1
calls = 0
line = "3"
read(line, *) (x(next())%v(i), i=1,n)
if (calls /= 1 .or. x(1)%v(1) /= 3) error stop
n = 3
calls = 0
line = "7 8 9"
read(line, *) (x(next())%v(i), i=1,n)
if (calls /= 3 .or. x(1)%v(1) /= 7 .or. x(2)%v(2) /= 8 .or. x(3)%v(3) /= 9) error stop
contains
    subroutine read_legacy(u, n, a)
        integer, intent(in) :: u, n
        integer, intent(inout) :: a(1)
        integer :: i
        read(u) (a(i), i=1,n)
    end subroutine
end program
