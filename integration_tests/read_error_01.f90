program read_error_01
! An error in an item of a READ statement ends the data transfer: the other
! items keep their values, the status is that of the error, and the next READ
! starts at the next record.
implicit none
integer :: u, n, k, i, ios, y(3, 3), a(3)
integer(8) :: ios8
real(8) :: x(5)
character(4) :: s, t
character(40) :: msg

open(newunit=u, status='scratch', form='unformatted')
write(u) 5, 1d0, 2d0
write(u) 9
write(u) 1
rewind(u)

! The record is too short for x
read(u, iostat=ios) n, x
if (ios <= 0) error stop 1
if (n /= 5) error stop 2
read(u) k
if (k /= 9) error stop 3

! An item after the failed one
rewind(u)
k = -7
msg = ' '
read(u, iostat=ios, iomsg=msg) n, x, k
if (ios <= 0) error stop 4
if (msg == ' ') error stop 5
if (k /= -7) error stop 6
read(u) k
if (k /= 9) error stop 7

! IOSTAT= of another kind
rewind(u)
read(u, iostat=ios8) n, x, k
if (ios8 <= 0) error stop 8
read(u, iostat=ios8) k
if (ios8 /= 0 .or. k /= 9) error stop 9

! ERR= and END=
rewind(u)
read(u, err=10, end=20) n, x, k
error stop 10
20 error stop 11
10 read(u) k
if (k /= 9) error stop 12

! The bound of the loop is not read at the end of the file
read(u) n
n = 10
y = 0
read(u, iostat=ios) n, (y(1, i), i=1,n)
if (ios >= 0) error stop 13
if (any(y /= 0)) error stop 14
backspace(u)
read(u, end=30) n, (y(1, i), i=1,n)
error stop 15
30 continue

! The error is inside a loop
rewind(u)
write(u) 1, 2, 3
write(u) 9
rewind(u)
y = 0
k = -7
read(u, iostat=ios) (y(1, i), y(2, i), i=1,3), k
if (ios <= 0) error stop 16
if (y(1, 1) /= 1 .or. y(2, 1) /= 2 .or. y(1, 2) /= 3) error stop 17
if (y(2, 2) /= 0 .or. any(y(:, 3) /= 0) .or. k /= -7) error stop 18
read(u) k
if (k /= 9) error stop 19
close(u)

! List-directed input
open(newunit=u, status='scratch')
write(u, '(a)') '1 x 3', '7', 'x', '8', '2 3 y 5', '9'
rewind(u)
k = -7
read(u, *, iostat=ios) n, i, k
if (ios <= 0) error stop 20
if (n /= 1 .or. k /= -7) error stop 21
read(u, *) k
if (k /= 7) error stop 22
read(u, *, iostat=ios) i, k
if (ios <= 0) error stop 23
read(u, *) k
if (k /= 8) error stop 24
k = -7
a = 0
read(u, *, iostat=ios) a, k
if (ios <= 0) error stop 25
if (a(1) /= 2 .or. a(2) /= 3 .or. k /= -7) error stop 26
read(u, *) k
if (k /= 9) error stop 27

! The end of the file inside the list
backspace(u)
k = -7
s = '-'
t = '-'
read(u, *, iostat=ios) s, t, k
if (ios >= 0) error stop 28
if (s /= '9' .or. t /= '-' .or. k /= -7) error stop 29
close(u)
print *, 'ok'
end program
