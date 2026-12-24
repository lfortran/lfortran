program read_141
! READ without items from unit 5 when it is connected to a file, and not to
! standard input: it must skip a record of that file.
implicit none
integer :: i, n, u

open(unit=5, file="read_141.txt", status="replace", form="formatted")
do i = 1, 6
    write(5, *) i
end do

rewind(5)
read(5, *)
read(5, *) n
if (n /= 2) error stop

u = 5
read(u, *)
read(u, *) n
if (n /= 4) error stop

do i = 1, 1
    read(5, *)
end do
read(5, *) n
if (n /= 6) error stop
close(5, status="delete")
end program
