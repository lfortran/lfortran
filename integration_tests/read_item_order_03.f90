! After an error or the end of the file, the functions in the bounds and the
! subscripts of the later items of a READ are not called, and a vector
! subscript that is not a variable is evaluated after the items before it.
! GFortran calls such functions after an error, and evaluates such a vector
! subscript before the statement.
module read_item_order_03_m
implicit none
integer :: calls = 0
contains
    integer function counted(k)
        integer, intent(in) :: k
        calls = calls + 1
        counted = k
    end function
end module

program read_item_order_03
use read_item_order_03_m
implicit none
integer :: u, n, i, stat, a(6), b(2, 2)
character(20) :: line

open(newunit=u, status="scratch")
write(u, "(a)") "x 1 2", "2 5 x", "2 7"
rewind(u)
n = 100; a = 0
read(u, *, iostat=stat) n, a(1:counted(n)), (a(i), i=1,counted(n)), a(counted(n))
if (stat <= 0 .or. calls /= 0) error stop
read(u, *, iostat=stat) n, (b(i, counted(1)), a(counted(i)), i=1,n), a(counted(n))
if (stat <= 0 .or. calls /= 2 .or. b(1, 1) /= 5) error stop
calls = 0
read(u, *, iostat=stat) n, a(1), a(counted(3)), a(counted(4):5)
if (stat >= 0 .or. calls /= 1 .or. a(1) /= 7) error stop
close(u)

calls = 0
line = "3 1 x"
read(line, *, err=10) n, a(1:2), a(counted(3))
error stop
10 if (n /= 3 .or. calls /= 0) error stop

open(newunit=u, status="scratch", form="unformatted", access="stream")
write(u) 3, 4, 5, 6, 2
rewind(u)
n = 1; a = 0
read(u) n, a([(i, i=n,1,-1)])
if (n /= 3 .or. any(a /= [6, 5, 4, 0, 0, 0])) error stop
read(u, iostat=stat) n, a(1), a(counted(2))
if (stat >= 0 .or. n /= 2 .or. calls /= 0) error stop
close(u)
end program
