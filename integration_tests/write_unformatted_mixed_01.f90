program write_unformatted_mixed_01
! Unformatted sequential records after WRITE, READ, BACKSPACE and REWIND in
! turn. The runtime positions the file only when it is needed (#21508).
implicit none
integer, parameter :: n = 3000
integer :: u, i, k, ios
integer :: a(7), b(7)
character(5) :: c

open(newunit=u, file="write_unformatted_mixed_01.tmp", form="unformatted", status="replace")

! many small records, more than one buffer
do i = 1, n
    write(u) i
end do
call check(n, 0)

! a WRITE directly after a READ in the middle ends the file
do i = 1, 2000
    read(u) k
end do
write(u) -1
write(u) -2
call check(2000, 2)

! a record is replaced after BACKSPACE, also after a READ of it
backspace(u)
write(u) -3
backspace(u)
read(u) k
if (k /= -3) error stop 1
backspace(u)
write(u) -2
call check(2000, 2)

! WRITE, BACKSPACE and READ in turn
rewind(u)
do i = 1, n
    write(u) i
    if (mod(i, 7) == 0) then
        backspace(u)
        read(u) k
        if (k /= i) error stop 2
    end if
    if (mod(i, 11) == 0) then
        backspace(u)
        backspace(u)
        read(u) k
        if (k /= i - 1) error stop 3
        write(u) i
    end if
end do
call check(n, 0)

! READ to the end of the file, step back and append
do
    read(u, iostat=ios) k
    if (ios /= 0) exit
end do
backspace(u)
write(u) -1
write(u) -2
call check(n, 2)

! records of different lengths, one of them empty
rewind(u)
a = [1, 2, 3, 4, 5, 6, 7]
write(u) a
write(u)
write(u) "abcde", 8
rewind(u)
read(u) b(1:2)
read(u)
write(u) "vwxyz", 9
rewind(u)
b = 0
read(u) b
if (any(b /= a)) error stop 4
read(u)
read(u) c, k
if (c /= "vwxyz" .or. k /= 9) error stop 5
read(u, iostat=ios) k
if (ios >= 0) error stop 6
close(u, status="delete")
print *, "ok"

contains

subroutine check(m, extra)
! The file has the records 1, ..., m and then -1, ..., -extra. The file is
! left at its end, or at its start if there are no extra records.
integer, intent(in) :: m, extra
integer :: j, x, stat
rewind(u)
do j = 1, m
    read(u) x
    if (x /= j) error stop 10
end do
do j = 1, extra
    read(u) x
    if (x /= -j) error stop 11
end do
read(u, iostat=stat) x
if (stat >= 0) error stop 12
if (extra > 0) then
    backspace(u)
else
    rewind(u)
end if
end subroutine
end program
