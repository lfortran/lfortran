! After an error or the end of the file, a READ does not process its later
! items: a bound or subscript can use an item that was not read. What was read
! before stays defined, and the next READ starts at the right record.
program read_item_order_02
implicit none
integer, parameter :: huge_n = 1000000000
integer :: big = huge_n, u, n, m, i, stat, a(4), b(2, 2), stats(2)
integer(8) :: stat8
integer(2) :: stat2
character(60) :: line, msg

open(newunit=u, status="scratch")
write(u, "(a)") "x 1 2", "2 5 x", "2 7 8", "2 1"
rewind(u)
! The item that gives the bound is not read
n = huge_n; a = 0; msg = ""
read(u, *, iostat=stat, iomsg=msg) n, a(1:n), (a(i), i=1,n)
if (stat <= 0 .or. any(a /= 0) .or. msg == "") error stop
! An item in a loop is not read: the loop ends
b = 0; a = 0
read(u, *, iostat=stat8) n, (b(i, 1), i=1,n), a(big)
if (stat8 <= 0 .or. b(1, 1) /= 5) error stop
! The next READ takes the next record
read(u, *, iostat=stats(2)) n, a(1:n)
if (stats(2) /= 0 .or. n /= 2 .or. any(a /= [7, 8, 0, 0])) error stop
! End of file
a = 0
read(u, *, iostat=stat2) n, a(1:n), a(big)
if (stat2 >= 0 .or. n /= 2 .or. a(1) /= 1) error stop
close(u)
line = ""
n = huge_n
read(line, *, end=10) n, a(1:n)
error stop
10 continue

! ERR=, internal file
line = "3 1 2 x"
a = 0
read(line, *, err=20) n, a(1:n), a(big)
error stop
20 if (n /= 3 .or. any(a(1:2) /= [1, 2])) error stop

! A record that is too short
open(newunit=u, status="scratch", form="unformatted")
write(u) 2, 5
write(u) 6
rewind(u)
a = 0
read(u, iostat=stat) n, (a(i), i=1,n), a(big)
if (stat <= 0 .or. n /= 2) error stop
read(u, iostat=stat) n
if (stat /= 0 .or. n /= 6) error stop
n = huge_n
read(u, iostat=stat) n, a(n)
if (stat >= 0) error stop
close(u)

! ... for elements that are not contiguous, or in several columns
open(newunit=u, status="scratch", form="unformatted")
write(u) 4, 5, 6, 7
write(u) 2, 5, 6, 7
write(u) 6
rewind(u)
a = 0
read(u, iostat=stat) n, (a(i), i=n,1,-1)
if (stat <= 0 .or. any(a /= [0, 7, 6, 5]) .or. i /= 0) error stop
b = 0
read(u, iostat=stat) n, ((b(i, m), m=1,n), i=1,n)
if (stat <= 0 .or. any(b(1, :) /= [5, 6]) .or. b(2, 1) /= 7) error stop
! The subscript of IOSTAT= has the value from before the statement
n = 1; stats = -5
read(u, iostat=stats(n)) n
if (any(stats /= [0, -5]) .or. n /= 6) error stop
close(u)

! The record of a direct file does not exist, or the position is not valid
open(newunit=u, status="scratch", form="unformatted", access="direct", recl=8)
write(u, rec=1) 2, 5
n = huge_n
read(u, rec=5, iostat=stat) n, a(n)
if (stat == 0) error stop
read(u, rec=1, iostat=stat) n, a(n)
if (stat /= 0 .or. a(2) /= 5) error stop
close(u)
print *, "ok"
end program
